module Sonowz.Noti.MessageQueue.DB
  ( runMQueueDBNoti,
  )
where

import Sonowz.Core.DB.Pool (DBEffects, withDBConn)
import Sonowz.Core.DB.Utils (maybeToException)
import Sonowz.Core.MessageQueue.Effect (MessageQueue (..))
import Sonowz.Noti.Imports
import Sonowz.Noti.Notification.DB.Queries (insertNotification, selectOneNotification)
import Sonowz.Noti.Notification.Types (Notification)

runMQueueDBNoti :: (Members DBEffects r) => Sem (MessageQueue Notification : r) a -> Sem r a
runMQueueDBNoti = interpret $ \case
  Enqueue notification ->
    void
      $ maybeToException "enqueue notification"
      $ withDBConn
        (\connection -> liftIO $ insertNotification connection notification)
  Dequeue -> withDBConn (liftIO . selectOneNotification)
