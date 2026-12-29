module Sonowz.Auth.OAuth
  ( module Sonowz.Auth.OAuth.Types,
    module Sonowz.Auth.OAuth.Google,
    fetchUserInfoFromExchangeToken,
  )
where

import Control.Exception.Safe qualified as Exception
import Network.HTTP.Client (Manager)
import Network.OAuth.OAuth2 (ExchangeToken, OAuth2Token (..), fetchAccessToken)
import Sonowz.Auth.Imports
import Sonowz.Auth.OAuth.Google
import Sonowz.Auth.OAuth.Types

-- This function throws 'OAuthException'
fetchUserInfoFromExchangeToken :: Manager -> FetchOAuthUser -> ExchangeToken -> IO OAuthUser
fetchUserInfoFromExchangeToken tlsManager fetchOAuthUser exchangeToken = do
  oauthResult <- throwOAuthError =<< runExceptT (fetchAccessToken tlsManager fetchOAuthUser.oauthInfo exchangeToken)
  let accessToken' = accessToken oauthResult
  throwGetUserError =<< fetchOAuthUser.getOAuthUser tlsManager accessToken'
  where
    throwOAuthError = either (Exception.throw . OAuthException . show) pure
    throwGetUserError = either (Exception.throw . OAuthException) pure
