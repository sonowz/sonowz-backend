{-# LANGUAGE TemplateHaskell #-}

module Sonowz.Core.MessageQueueThread.Effect
  ( MessageQueueStream (..),
    doStreamLoop,
    StreamHandler,
    StreamResult (..),
    runMQueueStream,
  )
where

import Sonowz.Core.Imports
import Sonowz.Core.MessageQueue.Effect (MessageQueue, dequeue, enqueue)
import Sonowz.Core.Time.Effect (Time, threadDelay)

data MessageQueueStream received sent m a where
  DoStreamLoop :: MessageQueueStream received sent m ()

makeSem ''MessageQueueStream

type StreamHandler r received sent = received -> Sem r (StreamResult sent)

data StreamResult sent = HSend sent | HSendTerminate sent | HContinue | HTerminate

runMQueueStream ::
  (Members '[Time, MessageQueue received, MessageQueue sent] r) =>
  StreamHandler r received sent ->
  Sem (MessageQueueStream received sent : r) a ->
  Sem r a
runMQueueStream handler = interpret $ \case
  DoStreamLoop -> runStreamLoop handler

runStreamLoop ::
  (Members '[Time, MessageQueue received, MessageQueue sent] r) => StreamHandler r received sent -> Sem r ()
runStreamLoop handler = do
  message :: received <- dequeueBlocking
  result :: StreamResult sent <- handler message
  case result of
    HContinue -> runStreamLoop handler
    HTerminate -> pass
    HSend outgoing -> enqueue outgoing >> runStreamLoop handler
    HSendTerminate outgoing -> enqueue outgoing >> pass

dequeueBlocking :: (Members '[Time, MessageQueue received] r) => Sem r received
dequeueBlocking =
  dequeue >>= \case
    Just message -> pure message
    Nothing -> threadDelay (10 ^ 6) >> dequeueBlocking
