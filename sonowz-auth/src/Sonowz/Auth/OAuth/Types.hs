module Sonowz.Auth.OAuth.Types
  ( FetchOAuthUser (..),
    OAuthUser (..),
    OAuthException (..),
    UserInfo (..),
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Time (UTCTime)
import Network.HTTP.Client (Manager)
import Network.OAuth.OAuth2 (AccessToken, OAuth2)
import Servant.Auth.Server (FromJWT, ToJWT)
import Sonowz.Auth.Imports
import Sonowz.Core.DB.Field (Uid)
import Text.Show qualified as Show
import URI.ByteString (URI)

newtype OAuthException = OAuthException Text
  deriving stock (Show)
  deriving anyclass (Exception)

data FetchOAuthUser = FetchOAuthUser
  { oauthClientURL :: URI -> Text -> URI, -- (Redirect URL, State) as parameter
    oauthInfo :: OAuth2,
    oauthRegisterURL :: URI, -- Register URL in this 'sonowz-auth' service
    getOAuthUser :: Manager -> AccessToken -> IO (Either Text OAuthUser)
  }

data OAuthUser = OAuthUser
  { provider :: Text,
    userId :: Text, -- This must be unique within same provider
    representation :: Text -- This is representation of user
  }
  deriving stock (Eq)

instance Show.Show OAuthUser where
  show (OAuthUser _ _ representation) = toString representation

data UserInfo = UserInfo
  { uid :: Uid,
    oauthProvider :: Text,
    oauthId :: Text,
    representation :: Text,
    createdTime :: UTCTime
  }
  deriving stock (Show, Generic)

instance ToJSON UserInfo

instance ToJWT UserInfo

instance FromJSON UserInfo

instance FromJWT UserInfo
