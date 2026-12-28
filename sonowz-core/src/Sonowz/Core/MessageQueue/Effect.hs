{-# LANGUAGE TemplateHaskell #-}

module Sonowz.Core.MessageQueue.Effect
  ( MessageQueue (..),
    enqueue,
    dequeue,
  )
where

import Sonowz.Core.Imports

data MessageQueue message m a where
  Enqueue :: message -> MessageQueue message m ()
  Dequeue :: MessageQueue message m (Maybe message)

makeSem ''MessageQueue
