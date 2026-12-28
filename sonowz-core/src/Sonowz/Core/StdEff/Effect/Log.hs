{-# LANGUAGE TemplateHaskell #-}

module Sonowz.Core.StdEff.Effect.Log
  ( StdLog,
    logDebug,
    logInfo,
    logWarning,
    logError,
    logException,
    logDebugIO,
    logInfoIO,
    logWarningIO,
    logErrorIO,
    logExceptionIO,
    setStdLogActionLevel,
    Severity (..),
    runStdLogIO,
    ignoreStdLog,
  )
where

import Colog.Core.Action (LogAction (..), hoistLogAction)
import Colog.Core.Severity (Severity (..), filterBySeverity)
import Control.Concurrent (ThreadId, myThreadId)
import Data.Time.LocalTime (ZonedTime)
import GHC.IO (unsafePerformIO)
import GHC.Stack qualified as Stack
import Sonowz.Core.Imports
import Sonowz.Core.Time.Effect (Time, getTime, timeToIOFinal)
import System.Console.ANSI
  ( Color (Blue, Green, Red, Yellow),
    ColorIntensity (Vivid),
    ConsoleLayer (Foreground),
    SGR (Reset, SetColor),
    setSGRCode,
  )

-- TODO: fix callstack off-by-one error

-- StdLog Effect --

data StdLog m a where
  LogDebug :: (HasCallStack) => Text -> StdLog m ()
  LogInfo :: (HasCallStack) => Text -> StdLog m ()
  LogWarning :: (HasCallStack) => Text -> StdLog m ()
  LogError :: (HasCallStack) => Text -> StdLog m ()
  LogException :: (HasCallStack, Exception e) => e -> StdLog m ()

makeSem ''StdLog

runStdLogIO :: (Member (Final IO) r) => Sem (StdLog : r) a -> Sem r a
runStdLogIO =
  interpret
    $ timeToIOFinal
    <$> \case
      LogDebug message -> withFrozenCallStack $ log Debug message
      LogInfo message -> withFrozenCallStack $ log Info message
      LogWarning message -> withFrozenCallStack $ log Warning message
      LogError message -> withFrozenCallStack $ log Error message
      LogException exception -> withFrozenCallStack $ log Error (show $ displayException exception)

ignoreStdLog :: Sem (StdLog : r) a -> Sem r a
ignoreStdLog = interpret $ \case
  LogDebug _ -> pass
  LogInfo _ -> pass
  LogWarning _ -> pass
  LogError _ -> pass
  LogException _ -> pass

log :: (Members '[Time, Final IO] r, HasCallStack) => Severity -> Text -> Sem r ()
log severity message = withFrozenCallStack $ makeStdMessage severity message >>= unLogAction stdLogAction

-- IO Logging --

logIO :: (HasCallStack) => Severity -> Text -> IO ()
logIO severity message = withFrozenCallStack $ makeStdMessageIO severity message >>= unLogAction stdLogActionIO

logDebugIO :: (HasCallStack) => Text -> IO ()
logDebugIO = withFrozenCallStack $ logIO Debug

logInfoIO :: (HasCallStack) => Text -> IO ()
logInfoIO = withFrozenCallStack $ logIO Info

logWarningIO :: (HasCallStack) => Text -> IO ()
logWarningIO = withFrozenCallStack $ logIO Warning

logErrorIO :: (HasCallStack) => Text -> IO ()
logErrorIO = withFrozenCallStack $ logIO Error

logExceptionIO :: (HasCallStack) => (Exception e) => e -> IO ()
logExceptionIO exception = withFrozenCallStack $ logIO Error (show $ displayException exception)

-- LogAction Type --

stdLogActionLevelReference :: IORef Severity
stdLogActionLevelReference = unsafePerformIO $ newIORef Debug
{-# NOINLINE stdLogActionLevelReference #-}

-- Use this function to change logging level
setStdLogActionLevel :: Severity -> IO ()
setStdLogActionLevel = writeIORef stdLogActionLevelReference

-- This function has 'unsafePerformIO' inside..
stdLogAction :: (Member (Final IO) r) => LogAction (Sem r) StdMessage
stdLogAction = filterBySeverity logLevel (.stdMessageSeverity) logAction
  where
    logLevel = unsafePerformIO $ readIORef stdLogActionLevelReference
    logAction = fmtStdMessage >$< LogAction (embedFinal <$> putTextLn)
{-# NOINLINE stdLogAction #-}

stdLogActionIO :: LogAction IO StdMessage
stdLogActionIO = hoistLogAction runFinal stdLogAction

-- Message Type --

data StdMessage = StdMessage
  { stdMessageText :: Text,
    stdMessageSeverity :: Severity,
    stdMessageCallStack :: CallStack,
    stdMessageThreadId :: ThreadId,
    stdMessageTime :: ZonedTime
  }

makeStdMessage ::
  (Members '[Time, Final IO] r, HasCallStack) => Severity -> Text -> Sem r StdMessage
makeStdMessage severity messageText = withFrozenCallStack $ do
  let messageCallStack = callStack
  messageThreadId <- embedFinal myThreadId
  messageTime <- getTime
  pure
    StdMessage
      { stdMessageText = messageText,
        stdMessageSeverity = severity,
        stdMessageCallStack = messageCallStack,
        stdMessageThreadId = messageThreadId,
        stdMessageTime = messageTime
      }

makeStdMessageIO :: (HasCallStack) => Severity -> Text -> IO StdMessage
makeStdMessageIO severity messageText = withFrozenCallStack (makeStdMessage severity messageText & timeToIOFinal & runFinal)

fmtStdMessage :: StdMessage -> Text
fmtStdMessage message =
  withPadding 34 (show message.stdMessageTime)
    <> showSourceLoc message.stdMessageCallStack
    <> " "
    <> showThreadId message.stdMessageThreadId
    <> " "
    <> showSeverity message.stdMessageSeverity
    <> ": "
    <> message.stdMessageText

braceWithPadding :: Int -> Text -> Text
braceWithPadding padding text = "[" <> withPadding padding text <> "]"

withPadding :: Int -> Text -> Text
withPadding padding text = text <> stimes paddingCount " " where paddingCount = max 1 (padding - lengthText text)

sourcePaddingCount :: Int
sourcePaddingCount = 65

showSeverity :: Severity -> Text
showSeverity = \case
  Debug -> color Blue "DEBUG   "
  Info -> color Green "INFO    "
  Warning -> color Yellow "WARNING "
  Error -> color Red "ERROR   "
  where
    color :: Color -> Text -> Text
    color colorValue text =
      toText (setSGRCode [SetColor Foreground Vivid colorValue]) <> text <> toText (setSGRCode [Reset])

showSourceLoc :: CallStack -> Text
showSourceLoc callStackValue = braceWithPadding sourcePaddingCount showCallStack
  where
    showCallStack :: Text
    showCallStack = case getCallStack callStackValue of
      -- TODO: fix callstack inconsistency between 'log' effect and 'logIO'
      (_, location) : (callerName, _) : _ | location.srcLocModule /= "Sonowz.Core.StdEff.Effect.Log" -> showLoc callerName location
      _ : (_, location) : (callerName, _) : _ -> showLoc callerName location
      _ -> "<unknown loc>"

    showLoc :: String -> Stack.SrcLoc -> Text
    showLoc name location =
      toText location.srcLocModule <> "." <> toText name <> "#" <> show location.srcLocStartLine

showThreadId :: ThreadId -> Text
showThreadId = braceWithPadding 14 . show
