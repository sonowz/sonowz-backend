{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module Sonowz.Auth.Web.OAuth.Combinators
  ( RequireAuth301,
    RequireAuth401,
    RequireAuthMaybe,
    auth301,
    auth401,
    authMaybe,
    authMaybe',
    LoginRedirectURL (..),
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Relude.Extra.Newtype (un)
import Servant (ServerError (errBody, errHeaders), err301, err401)
import Servant.Auth.Server (Auth, AuthResult (..), Cookie, FromJWT, JWT, ToJWT)
import Sonowz.Auth.Imports
import Sonowz.Auth.OAuth.Types (UserInfo)
import Sonowz.Auth.Web.OAuth.Types (LoginRedirectURL (..))
import URI.ByteString (serializeURIRef')

type RequireAuth301 = Auth '[JWT, Cookie] (AuthUserInfo "301")

type RequireAuth401 = Auth '[JWT, Cookie] (AuthUserInfo "401")

type RequireAuthMaybe = Auth '[JWT, Cookie] (AuthUserInfo "maybe")

-- Phantom type to distinguish between response types
newtype AuthUserInfo a = AuthUserInfo {userInfo :: UserInfo} deriving (Show, FromJSON, ToJSON, FromJWT, ToJWT) via UserInfo

auth301 ::
  (Members '[Reader LoginRedirectURL, Error ServerError] r) =>
  AuthResult (AuthUserInfo "301") ->
  Sem r UserInfo
auth301 authResult = do
  loginRedirectURL <- coerce <$> ask
  authEither
    (pure . un)
    (\a -> throw (err301 {errBody = "Authentication failed with: " <> show a, errHeaders = [("Location", serializeURIRef' loginRedirectURL)]}))
    authResult

auth401 :: (Member (Error ServerError) r) => AuthResult (AuthUserInfo "401") -> Sem r UserInfo
auth401 = authEither (pure . un)
  $ \a -> throw (err401 {errBody = "Authentication failed with: " <> show a})

authMaybe :: AuthResult (AuthUserInfo "maybe") -> Sem r (Maybe UserInfo)
authMaybe = pure . authMaybe'

authMaybe' :: AuthResult (AuthUserInfo "maybe") -> Maybe UserInfo
authMaybe' = authEither (Just . un) (const Nothing)

authEither :: (a -> c) -> (AuthResult a -> c) -> AuthResult a -> c
authEither f _ (Authenticated value) = f value
authEither _ g auth = g auth
