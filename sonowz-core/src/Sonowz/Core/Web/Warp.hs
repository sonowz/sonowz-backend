module Sonowz.Core.Web.Warp
  ( runAppWithAccessLog,
  )
where

import Data.Text qualified as Text
import Network.HTTP.Types (Status (..))
import Network.Wai (Application, Request (..))
import Network.Wai.Handler.Warp (Port, defaultSettings, runSettings, setLogger, setPort)
import Sonowz.Core.Imports
import Sonowz.Core.StdEff.Effect.Log (logInfoIO)
import System.Console.ANSI
  ( Color (Green),
    ColorIntensity (Dull),
    ConsoleLayer (Foreground),
    SGR (Reset, SetColor),
    setSGRCode,
  )

runAppWithAccessLog :: (HasCallStack) => Port -> Application -> IO ()
runAppWithAccessLog port = runSettings settings
  where
    settings = setPort port $ setLogger logger defaultSettings
    logger :: Request -> Status -> Maybe Integer -> IO ()
    logger request status fileSize =
      logInfoIO
        $ toText (setSGRCode [SetColor Foreground Dull Green])
        <> logText
        <> toText (setSGRCode [Reset])
      where
        logText =
          Text.intercalate " "
            $ [ decodeUtf8 request.requestMethod,
                decodeUtf8 request.rawPathInfo,
                show status.statusCode,
                decodeUtf8 status.statusMessage
              ]
            <> (show <$> maybeToList fileSize)
