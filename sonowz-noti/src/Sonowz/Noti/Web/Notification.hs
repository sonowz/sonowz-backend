module Sonowz.Noti.Web.Notification
  ( NotificationAPI,
    notificationHandler,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Servant (JSON, Post, ReqBody, ServerT, (:>))
import Sonowz.Core.MessageQueue.Effect (MessageQueue, enqueue)
import Sonowz.Noti.Imports
import Sonowz.Noti.Notification.Types (Notification (..), NotificationBody (..), NotificationType (..))

type NotificationAPI = "notifications" :> "email" :> ReqBody '[JSON] NotificationRequest :> Post '[JSON] ()

data NotificationRequest = NotificationRequest
  { title :: Text,
    body :: Text
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON, ToJSON)

notificationHandler :: (Members '[MessageQueue Notification] r) => ServerT NotificationAPI (Sem r)
notificationHandler request = do
  let notification = Notification Email request.title (TextBody request.body) Nothing
  enqueue notification
