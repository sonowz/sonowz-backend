module Sonowz.Core.MessageQueue.Effect.State
  ( runMQueueState,
    removeMQueueState,
  )
where

import Data.List (partition)
import Sonowz.Core.Imports
import Sonowz.Core.MessageQueue.Effect (MessageQueue (..))

runMQueueState :: Sem (MessageQueue message : r) a -> Sem (AtomicState [message] : r) a
runMQueueState = reinterpret $ \case
  Enqueue message -> atomicState' $ \messages -> (messages <> [message], ())
  Dequeue -> atomicState' pop
    where
      pop (message : messages) = (messages, Just message)
      pop messages = (messages, Nothing)

-- Returns False if no item were removed
removeMQueueState :: (Member (AtomicState [message]) r) => (message -> Bool) -> Sem r Bool
removeMQueueState predicate = atomicState' remove
  where
    remove messages =
      let (removed, remaining) = partition predicate messages
       in (remaining, not (null removed))
