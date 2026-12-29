{-# LANGUAGE Arrows #-}

module Sonowz.Auth.OAuth.DB.Queries
  ( selectOrInsertOAuthUser,
    selectUser,
    selectTotalUserCount,
  )
where

import Control.Arrow (returnA)
import Data.Profunctor (dimap)
import Database.PostgreSQL.Simple (Connection)
import Database.PostgreSQL.Simple.Transaction (withTransaction)
import Opaleye
import Sonowz.Auth.Imports hiding (null)
import Sonowz.Auth.OAuth (OAuthUser (..), UserInfo)
import Sonowz.Auth.OAuth qualified as OAuth (UserInfo (..))
import Sonowz.Auth.OAuth.DB.Types
import Sonowz.Core.DB.CRUD (CRUDQueries (..), getCRUDQueries)
import Sonowz.Core.DB.Field (Uid)
import Sonowz.Core.DB.Utils (maybeToExceptionIO, nullify)

-- Table declarations --

{-
CREATE TABLE public.user_info (
    uid serial PRIMARY KEY NOT NULL,
    oauth_provider text NOT NULL,
    oauth_id text NOT NULL,
    representation text,
    created_time timestamp with time zone DEFAULT now() NOT NULL
);
ALTER TABLE ONLY public.user_info
    ADD CONSTRAINT unique_oauth UNIQUE (oauth_provider, oauth_id);
-}

userTable :: UserTable
userTable = table "user_info" (pUser userFields)

userFields =
  User
    { uid = tableField "uid",
      oauthProvider = tableField "oauth_provider",
      oauthId = tableField "oauth_id",
      representation = tableField "representation",
      createdTime = tableField "created_time"
    }

emptyAggUser =
  User
    { uid = nullify,
      oauthProvider = nullify,
      oauthId = nullify,
      representation = nullify,
      createdTime = nullify
    }

-- Public Interfaces --

selectOrInsertOAuthUser :: (HasCallStack) => Connection -> OAuthUser -> IO UserInfo
selectOrInsertOAuthUser connection (oauthToWriteDto -> writeFields) = withTransaction connection $ do
  maybeUserDto <- (<|>) <$> selectResult <*> insertResult
  let maybeUser = fromDto <$> maybeUserDto
  maybeToExceptionIO "Insert/Select userInfo failed" maybeUser
  where
    selectResult = listToMaybe <$> runSelect connection (qSelectUserByOAuth userTable writeFields)
    insertResult = listToMaybe <$> runInsert connection (qInsertUser userTable writeFields)

selectUser :: (HasCallStack) => Connection -> Uid -> IO (Maybe UserInfo)
selectUser = crudSet.crudRead

selectTotalUserCount :: (HasCallStack) => Connection -> IO Int
selectTotalUserCount connection = toInt <<$>> headOrError =<< runSelect connection (qSelectUserCount userTable)
  where
    headOrError = maybeToExceptionIO "Counting failed" . viaNonEmpty head
    toInt = fromIntegral :: Int64 -> Int

-- Queries --

qSelectUserByOAuth :: UserTable -> UserInfoWriteDto -> Select UserFieldR
qSelectUserByOAuth table user = proc () -> do
  selected <- selectTable table -< ()
  restrict -< toFields user.oauthProvider .== selected.oauthProvider
  restrict -< toFields user.oauthId .== selected.oauthId
  returnA -< selected

qSelectUserCount :: UserTable -> Select (Field SqlInt8)
qSelectUserCount table =
  (.uid) <$> aggregate (pUser $ emptyAggUser {uid = count}) (selectTable table)

qInsertUser :: UserTable -> UserInfoWriteDto -> Insert [UserInfoDto]
qInsertUser table user =
  Insert
    { iTable = table,
      iRows = [toFields user],
      iReturning = rReturning id,
      iOnConflict = Just doNothing
    }

-- Private Functions --

crudSet :: CRUDQueries Uid UserInfo UserInfo
crudSet = dimap toWriteDto fromDto $ getCRUDQueries userTable

fromDto :: UserInfoDto -> UserInfo
fromDto user =
  OAuth.UserInfo
    { uid = user.uid,
      oauthProvider = user.oauthProvider,
      oauthId = user.oauthId,
      representation = user.representation,
      createdTime = user.createdTime
    }

toWriteDto :: UserInfo -> UserInfoWriteDto
toWriteDto userInfo =
  User
    { uid = Nothing,
      oauthProvider = userInfo.oauthProvider,
      oauthId = userInfo.oauthId,
      representation = userInfo.representation,
      createdTime = Nothing
    }

oauthToWriteDto :: OAuthUser -> UserInfoWriteDto
oauthToWriteDto oauthUser =
  User
    { uid = Nothing,
      oauthProvider = oauthUser.provider,
      oauthId = oauthUser.userId,
      representation = oauthUser.representation,
      createdTime = Nothing
    }
