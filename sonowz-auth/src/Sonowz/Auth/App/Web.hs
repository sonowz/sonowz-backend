module Sonowz.Auth.App.Web
  ( AuthAPI,
    AuthHandlerEffects,
    server,
    runWithEffects,
  )
where

import Network.HTTP.Client (Manager)
import Polysemy.Resource (resourceToIOFinal)
import Servant (Handler, ServerError, ServerT, (:<|>) (..), (:>))
import Sonowz.Auth.Imports
import Sonowz.Auth.OAuth (FetchOAuthUser, GoogleAppInfo, fetchOAuthUserGoogle, identifierGoogle)
import Sonowz.Auth.Web.OAuth.Combinators (LoginRedirectURL (..))
import Sonowz.Auth.Web.OAuth.Login
  ( GetOAuthRedirectURL,
    LoginWithOAuth,
    getOAuthRedirectURLHandlerRedirect,
    loginWithOAuthHandlerRedirect,
  )
import Sonowz.Auth.Web.OAuth.Logout (LogoutOAuth, logoutOAuthHandler)
import Sonowz.Auth.Web.OAuth.Types (OAuthEnv)
import Sonowz.Core.DB.Pool (DBConnPool, DBEffects)
import Sonowz.Core.Web.WebAppEnv (WebAppEnv (..))
import URI.ByteString (URI, URIRef (uriPath))

type AuthAPI = Step1API :<|> Step2API :<|> LogoutAPI

type Step1API = "auth" :> (DefaultGetOAuthRedirectURL :<|> "google" :> GetOAuthRedirectURL)

type Step2API = "login" :> "google" :> LoginWithOAuth

type LogoutAPI = "logout" :> LogoutOAuth

type DefaultGetOAuthRedirectURL = GetOAuthRedirectURL

type AuthHandlerEffects =
  [ Reader WebAppEnv,
    Reader LoginRedirectURL,
    Reader OAuthEnv,
    Reader Manager,
    Error ServerError
  ]
    <> DBEffects

server :: (Members AuthHandlerEffects r) => WebAppEnv -> GoogleAppInfo -> ServerT AuthAPI (Sem r)
server env gAppInfo = step1API fetchSet' :<|> step2API fetchSet' :<|> logoutOAuthHandler
  where
    fetchSet' = fetchSet env gAppInfo

runWithEffects :: forall a. WebAppEnv -> OAuthEnv -> Manager -> DBConnPool -> Sem _ a -> Handler a
runWithEffects env oauthEnv manager dbPool (action :: (Members AuthHandlerEffects r) => Sem r a) =
  action
    & runReader env
    & runReader (loginRedirectURL env)
    & runReader oauthEnv
    & runReader manager
    & runReader dbPool
    & embedToFinal @IO
    & resourceToIOFinal
    & stdEffToWebHandler

step1API :: (Members AuthHandlerEffects r) => FetchSetOAuthUser -> ServerT Step1API (Sem r)
step1API (FetchSetOAuthUser fetchGoogle) = handlerDefault :<|> handlerGoogle
  where
    handlerDefault = handlerGoogle -- Default OAuth is Google
    handlerGoogle = getOAuthRedirectURLHandlerRedirect fetchGoogle

step2API :: (Members AuthHandlerEffects r) => FetchSetOAuthUser -> ServerT Step2API (Sem r)
step2API (FetchSetOAuthUser fetchGoogle) = handlerGoogle
  where
    handlerGoogle = loginWithOAuthHandlerRedirect fetchGoogle

-- This would be "https://sonowz.me/api/login/google"
loginRedirectURL :: WebAppEnv -> LoginRedirectURL
loginRedirectURL webAppEnv = LoginRedirectURL (oauthLoginURL webAppEnv)

oauthLoginURL :: WebAppEnv -> URI
oauthLoginURL webAppEnv =
  webDomain {uriPath = encodeUtf8 (webAppEnv.eWebAPIRoot <> "login/" <> identifierGoogle)}
  where
    webDomain = webAppEnv.eWebDomain

newtype FetchSetOAuthUser = FetchSetOAuthUser
  { fetchGoogle :: FetchOAuthUser
  }

fetchSet :: WebAppEnv -> GoogleAppInfo -> FetchSetOAuthUser
fetchSet webAppEnv gAppInfo =
  FetchSetOAuthUser
    { fetchGoogle =
        fetchOAuthUserGoogle
          gAppInfo
          (oauthLoginURL webAppEnv)
    }
