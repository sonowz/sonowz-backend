module Sonowz.Noti.Notification.Handler.Email
  ( EmailConfig (..),
    generateEmailNotification,
  )
where

import Network.Mail.Mime (Address, Mail, addressEmail, htmlPart, plainPart)
import Network.Mail.SMTP (sendMailWithLoginSTARTTLS', simpleMail)
import Sonowz.Noti.Imports
import Sonowz.Noti.Notification.Types

data EmailConfig = EmailConfig
  { email :: Address,
    password :: Text,
    hostname :: Text,
    port :: Int
  }

generateEmailNotification ::
  forall r.
  (Members '[Reader EmailConfig, Embed IO] r) =>
  Notification ->
  Sem r ()
generateEmailNotification notification = do
  config <- ask @EmailConfig
  liftIO
    $ sendMailWithLoginSTARTTLS'
      (toString config.hostname)
      (fromIntegral config.port)
      (toString $ addressEmail config.email)
      (toString config.password)
      (makeMail config notification)

makeMail :: EmailConfig -> Notification -> Mail
makeMail emailConfig notification =
  simpleMail from to cc bcc notification.title [bodyPart]
  where
    from = emailConfig.email
    to = [emailConfig.email]
    cc = []
    bcc = []
    bodyPart = case notification.body of
      HTMLBody html -> htmlPart $ fromStrict html
      TextBody text -> plainPart $ fromStrict text
