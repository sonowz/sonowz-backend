module Sonowz.Core.Web.HealthCheck
  ( HealthCheckAPI,
    HealthStatus (..),
    healthCheckHandlerSimple,
    healthCheckHandlerWithCheck,
  )
where

import Data.Aeson (ToJSON, encode)
import Servant
  ( Get,
    JSON,
    ServerError (errBody, errHeaders),
    ServerT,
    err503,
    (:>),
  )
import Sonowz.Core.Imports

newtype HealthStatus = HealthStatus {status :: Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

type HealthCheckAPI = "health" :> Get '[JSON] HealthStatus

healthCheckHandlerSimple :: ServerT HealthCheckAPI (Sem r)
healthCheckHandlerSimple = pure $ HealthStatus "UP"

healthCheckHandlerWithCheck :: (Member (Error ServerError) r) => Sem r Bool -> ServerT HealthCheckAPI (Sem r)
healthCheckHandlerWithCheck check = do
  result <- check
  if result
    then pure (HealthStatus "UP")
    else throw err503 {errBody = encode (HealthStatus "DOWN"), errHeaders = [("Content-Type", "application/json")]}
