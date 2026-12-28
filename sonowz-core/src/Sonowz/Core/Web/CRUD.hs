module Sonowz.Core.Web.CRUD
  ( CRUDAPI,
    CRUDHandlers (..),
    crudHandlerFromHandlers,
    crudHandlerFromDBQueries,
  )
where

import Control.Exception (AssertionFailed (AssertionFailed))
import Control.Exception.Safe qualified as Exception
import Data.Aeson (FromJSON, ToJSON)
import GHC.TypeLits (Symbol)
import Servant
  ( Capture,
    Delete,
    FromHttpApiData,
    Get,
    JSON,
    Post,
    Put,
    ReqBody,
    ServerError,
    ServerT,
    (:<|>) (..),
    (:>),
  )
import Sonowz.Core.DB.CRUD (CRUDQueries (..))
import Sonowz.Core.DB.Pool (DBEffects, withDBConn)
import Sonowz.Core.Imports
import Sonowz.Core.StdEff.Effect (webLiftIO)

type CRUDAPI uid writeDto item (path :: Symbol) =
  path :> Get '[JSON] [item]
    :<|> path :> Capture "uid" uid :> Get '[JSON] item
    :<|> path :> ReqBody '[JSON] writeDto :> Post '[JSON] item
    :<|> path :> Capture "uid" uid :> ReqBody '[JSON] writeDto :> Put '[JSON] item
    :<|> path :> Capture "uid" uid :> Delete '[JSON] ()

data CRUDHandlers uid writeDto item r = CRUDHandlers
  { list :: Sem r [item],
    read :: uid -> Sem r item,
    create :: writeDto -> Sem r item,
    update :: uid -> writeDto -> Sem r item,
    delete :: uid -> Sem r ()
  }

crudHandlerFromHandlers ::
  forall uid writeDto item (path :: Symbol) r.
  (Member (Error ServerError) r, FromJSON writeDto, ToJSON item, FromHttpApiData uid) =>
  CRUDHandlers uid writeDto item r ->
  ServerT (CRUDAPI uid writeDto item path) (Sem r)
crudHandlerFromHandlers handlers =
  handlers.list :<|> handlers.read :<|> handlers.create :<|> handlers.update :<|> handlers.delete

-- Throws 500 Internal Server Error when query fails
crudHandlerFromDBQueries ::
  forall uid writeDto item (path :: Symbol) r.
  ( Member (Error ServerError) r,
    Members DBEffects r,
    FromJSON writeDto,
    ToJSON item,
    FromHttpApiData uid
  ) =>
  CRUDQueries uid writeDto item ->
  ServerT (CRUDAPI uid writeDto item path) (Sem r)
crudHandlerFromDBQueries queries = crudHandlerFromHandlers crudHandler
  where
    crudHandler =
      CRUDHandlers
        { list = withDBConn $ \connection -> webLiftIO (queries.crudList connection),
          read = \uid -> withDBConn $ \connection -> webLiftIO (requireValue =<< queries.crudRead connection uid),
          create = \writeDto -> withDBConn $ \connection -> webLiftIO (requireValue =<< queries.crudCreate connection writeDto),
          update = \uid writeDto -> withDBConn $ \connection -> webLiftIO (requireValue =<< queries.crudUpdate connection uid writeDto),
          delete = \uid -> withDBConn $ \connection -> webLiftIO (requireSuccess =<< queries.crudDelete connection uid)
        }
    requireValue :: Maybe a -> IO a
    requireValue (Just value) = pure value
    requireValue Nothing = Exception.throw (AssertionFailed "Invalid query result")
    requireSuccess :: Bool -> IO ()
    requireSuccess True = pass
    requireSuccess False = Exception.throw (AssertionFailed "Invalid query result")
