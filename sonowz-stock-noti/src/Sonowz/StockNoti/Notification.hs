module Sonowz.StockNoti.Notification
  ( createNotification,
    StockNotificationType (..),
  )
where

import Control.Exception.Safe qualified as Exception
import Data.Time (Day)
import Database.PostgreSQL.Simple (Connection)
import Sonowz.Core.DB.CRUD (CRUDQueries (..))
import Sonowz.Core.DB.Pool (DBEffects, withDBConn)
import Sonowz.Core.DB.Utils (DatabaseException (..))
import Sonowz.Noti.Notification.DB.Queries (insertNotification)
import Sonowz.Noti.Notification.Types
  ( Notification (..),
    NotificationBody (TextBody),
    NotificationType (Email),
  )
import Sonowz.StockNoti.Imports
import Sonowz.StockNoti.Notification.Record.DB.Queries (findStockNotiRecord, stockNotiRecordCRUD)
import Sonowz.StockNoti.Notification.Record.DB.Types (StockNotiRecord' (..), StockNotiRecordWriteDto)
import Sonowz.StockNoti.Notification.Types (StockNotificationType (..))
import Sonowz.StockNoti.Stock.Types (StockSymbol)

createNotification :: (Members DBEffects r, HasCallStack) => StockSymbol -> StockNotificationType -> Day -> Sem r (Maybe Notification)
createNotification stockSymbol notificationType timestamp = withDBConn $ \connection -> do
  isAlreadyNotified <- checkAndInsertNotiRecord connection stockSymbol notificationType timestamp
  if isAlreadyNotified
    then do
      logDebug $ show stockSymbol <> " at " <> show timestamp <> " was already notified."
      pure Nothing
    else do
      logInfo $ "Creating notification for " <> show stockSymbol <> " in " <> show timestamp <> "..."
      maybeCreated <- liftIO $ insertNotification connection (makeNotification stockSymbol notificationType timestamp)
      case maybeCreated of
        Just notification -> pure $ Just notification
        Nothing -> liftIO $ Exception.throw (DatabaseException "Could not insert notification!")

makeNotification :: StockSymbol -> StockNotificationType -> Day -> Notification
makeNotification stockSymbol notificationType timestamp = Notification Email title body Nothing
  where
    title = "[Stock Notification] " <> show stockSymbol <> " " <> messageByNotificationType <> "!"
    messageByNotificationType = case notificationType of
      NotiGoldenCross -> "Golden Cross"
      NotiDeadCross -> "Dead Cross"
    body = TextBody $ "Notification timestamp: " <> show timestamp

checkAndInsertNotiRecord :: (Members DBEffects r) => Connection -> StockSymbol -> StockNotificationType -> Day -> Sem r Bool
checkAndInsertNotiRecord connection stockSymbol notificationType timestamp = do
  maybeRecord <- liftIO $ findStockNotiRecord connection stockSymbol notificationType timestamp
  case maybeRecord of
    Just _ -> pure True
    Nothing -> do
      let newRecord = StockNotiRecord' Nothing (show stockSymbol) (show notificationType) timestamp :: StockNotiRecordWriteDto
      liftIO $ stockNotiRecordCRUD.crudCreate connection newRecord
      pure False
