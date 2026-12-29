module Sonowz.Noti.Web.HealthCheck
  ( HealthCheckAPI,
    healthCheckHandler,
  )
where

import Database.PostgreSQL.Simple (Connection, Only (..), query_)
import Polysemy.Fail (Fail, failToError)
import Servant (ServerError (errBody), ServerT, err503)
import Sonowz.Core.DB.Pool (DBEffects, withDBConn)
import Sonowz.Core.Web.HealthCheck (HealthCheckAPI, healthCheckHandlerWithCheck)
import Sonowz.Noti.Imports

healthCheckHandler :: (Members (Error ServerError : DBEffects) r) => ServerT HealthCheckAPI (Sem r)
healthCheckHandler = healthCheckHandlerWithCheck (failToServerError $ withDBConn check)
  where
    failToServerError = failToError (\failMessage -> err503 {errBody = encodeUtf8 $ "Database connection failed: " <> failMessage})
    check :: (Members '[Fail, Error ServerError, Embed IO] r) => Connection -> Sem r Bool
    check connection = do
      [Only x] <- webLiftIO (query_ connection "SELECT 1" :: IO [Only Int])
      pure (x == 1)
