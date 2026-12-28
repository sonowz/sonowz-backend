{-# LANGUAGE TemplateHaskell #-}

module Sonowz.Core.Time.Effect
  ( Time (..),
    threadDelay,
    timeout,
    getTime,
    timeToIOFinal,
  )
where

import Control.Concurrent qualified as Concurrent
import Data.Time.LocalTime (ZonedTime, getZonedTime)
import Polysemy.Final (getInspectorS, interpretFinal)
import Polysemy.Internal.Strategy (liftS, runS)
import Sonowz.Core.Imports
import System.Timeout qualified as Timeout

data Time m a where
  ThreadDelay :: Integer -> Time m ()
  Timeout :: Int -> m a -> Time m (Maybe a)
  GetTime :: Time m ZonedTime

makeSem ''Time

timeToIOFinal :: (Member (Final IO) r) => Sem (Time : r) a -> Sem r a
timeToIOFinal = interpretFinal $ \case
  ThreadDelay microseconds -> liftS (threadDelayInteger microseconds)
  Timeout microseconds action -> do
    inspector <- getInspectorS
    action' <- runS action
    let result :: IO (Maybe (Maybe _)) = Timeout.timeout microseconds (inspect inspector <$> action')
    liftS $ join <$> result
  GetTime -> liftS getZonedTime

threadDelayInteger :: Integer -> IO ()
threadDelayInteger microseconds
  | microseconds > 10 ^ 9 = Concurrent.threadDelay (10 ^ 9) >> threadDelayInteger (microseconds - 10 ^ 9)
  | otherwise = Concurrent.threadDelay (fromIntegral microseconds)
