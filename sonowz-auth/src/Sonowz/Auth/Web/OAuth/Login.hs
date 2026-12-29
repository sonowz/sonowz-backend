module Sonowz.Auth.Web.OAuth.Login
  ( GetOAuthRedirectURL,
    getOAuthRedirectURLHandlerRedirect,
    getOAuthRedirectURLHandler,
    LoginWithOAuth,
    loginWithOAuthHandlerRedirect,
  )
where

import Control.Exception.Safe qualified as Exception
import Network.HTTP.Client (Manager)
import Network.HTTP.Types qualified as HTTP
import Network.OAuth.OAuth2 (ExchangeToken (..))
import Servant
  ( FromHttpApiData,
    Get,
    Header,
    NoContent (..),
    PlainText,
    QueryParam',
    Required,
    ServerError (errHeaders),
    ServerT,
    Strict,
    err301,
    getHeaders,
    (:>),
  )
import Servant.Auth.Server (acceptLogin)
import Sonowz.Auth.Imports
import Sonowz.Auth.OAuth (FetchOAuthUser (..), OAuthException (..), fetchUserInfoFromExchangeToken)
import Sonowz.Auth.OAuth.DB.Queries (selectOrInsertOAuthUser)
import Sonowz.Auth.Web.OAuth.Types (OAuthEnv)
import Sonowz.Core.DB.Pool (DBEffects, withDBConn)
import Sonowz.Core.Web.WebAppEnv (WebAppEnv (..))
import URI.ByteString (URI, serializeURIRef')

-- OAuth 1st step
type GetOAuthRedirectURL = Header "from" Referer :> Get '[PlainText] URI

-- OAuth 2nd step
type LoginWithOAuth = ReqParam "code" Text :> ReqParam "state" URI :> Get '[PlainText] URI

type ReqParam = QueryParam' '[Required, Strict]

newtype Referer = Referer Text
  deriving stock (Show, Eq)
  deriving (FromHttpApiData) via Text

type GetOAuthRedirectURLHandler =
  forall r.
  (Members '[Reader WebAppEnv, Error ServerError] r) =>
  FetchOAuthUser ->
  ServerT GetOAuthRedirectURL (Sem r)

-- Return as 301 response
getOAuthRedirectURLHandlerRedirect :: GetOAuthRedirectURLHandler
getOAuthRedirectURLHandlerRedirect fetchOAuthUser referer = do
  redirectURL <- getOAuthRedirectURLHandler fetchOAuthUser referer
  throw $ err301 {errHeaders = [("Location", serializeURIRef' redirectURL)]}

-- Return URL as response body
getOAuthRedirectURLHandler :: GetOAuthRedirectURLHandler
getOAuthRedirectURLHandler fetchOAuthUser referer = do
  webAppEnv <- ask @WebAppEnv
  let callbackURL = maybe (decodeUtf8 $ serializeURIRef' webAppEnv.eWebDomain) show referer
  let redirectURL = fetchOAuthUser.oauthClientURL fetchOAuthUser.oauthRegisterURL callbackURL
  pure redirectURL

type LoginWithOAuthEffects =
  [ Embed IO,
    Reader OAuthEnv,
    Reader Manager,
    Error ServerError
  ]
    <> DBEffects

type LoginWithOAuthHandler =
  forall r. (Members LoginWithOAuthEffects r) => FetchOAuthUser -> ServerT LoginWithOAuth (Sem r)

-- Return as 301 response
loginWithOAuthHandlerRedirect :: LoginWithOAuthHandler
loginWithOAuthHandlerRedirect fetchOAuthUser exchangeToken redirectURL =
  throw301 =<< loginWithOAuth fetchOAuthUser exchangeToken redirectURL
  where
    throw301 headers = throwS $ err301 {errHeaders = headers}
    throwS :: (Member (Error ServerError) r) => ServerError -> Sem r a
    throwS = throw

-- Return URL as response body (not OAuth spec)
{-
loginWithOAuthHandler :: LoginWithOAuthHandler
loginWithOAuthHandler f e r = uncurry addHeader <$> loginWithOAuth f e r
-}

loginWithOAuth ::
  (Members LoginWithOAuthEffects r, HasCallStack) =>
  FetchOAuthUser ->
  Text ->
  URI ->
  Sem r [HTTP.Header]
loginWithOAuth fetchOAuthUser exchangeToken redirectURL = do
  tlsManager <- ask
  -- Do HTTP request to auth server
  oauthUser <- liftIO $ fetchUserInfoFromExchangeToken tlsManager fetchOAuthUser (ExchangeToken exchangeToken)
  -- Insert to DB if new user, otherwise select from DB
  user <- withDBConn (\connection -> webLiftIO $ selectOrInsertOAuthUser connection oauthUser)
  -- Create new JWT
  (cookieSettings, jwtSettings) <- ask
  maybeApplyCookies <- liftIO $ acceptLogin cookieSettings jwtSettings user
  cookieHeaders <-
    getHeaders <$> case maybeApplyCookies of
      Nothing -> liftIO $ Exception.throw $ OAuthException "Unexpected Error"
      Just applyCookies -> pure $ applyCookies NoContent
  let redirectHeader = ("Location", serializeURIRef' redirectURL)
  -- Return SetCookie & Redirect headers
  pure (redirectHeader : cookieHeaders)
