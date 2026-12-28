module Sonowz.Core.DB.Pool
  ( DBConnPool,
    DBEffects,
    createConnPool,
    withDBConn,
    withDBConnIO,
  )
where

import Control.Exception.Safe qualified as Exception
import Data.Pool
  ( LocalPool,
    Pool,
    defaultPoolConfig,
    destroyResource,
    newPool,
    putResource,
    takeResource,
  )
import Database.PostgreSQL.Simple (ConnectInfo, Connection, close, connect, query_)
import Polysemy.Resource (Resource, bracket)
import Sonowz.Core.Imports
import Sonowz.Core.StdEff.Effect (StdEff, logDebugIO, logInfoIO)

newtype DBConnPool = DBConnPool (Pool Connection)

type DBEffects = Reader DBConnPool : Resource : Embed IO : StdEff

maxDBConnection :: Int
maxDBConnection = 10

createConnPool :: (MonadIO m, HasCallStack) => ConnectInfo -> m DBConnPool
createConnPool connectionInfo = liftIO $ do
  logDebugIO $ "DB connection pool was created. (Max connection: " <> show maxDBConnection <> ")"
  DBConnPool <$> newPool (defaultPoolConfig (connect connectionInfo) close 10.0 maxDBConnection)

withDBConnIO :: DBConnPool -> (Connection -> IO a) -> IO a
withDBConnIO (DBConnPool pool) action = Exception.bracket takeAction putAction doAction
  where
    takeAction = liftIO (getWorkingConnection pool)
    putAction (connection, localPool) = liftIO $ putResource localPool connection
    doAction = action . fst

withDBConn :: (Members DBEffects r) => (Connection -> Sem r a) -> Sem r a
withDBConn action = do
  DBConnPool pool <- ask
  let !takeAction = liftIO (getWorkingConnection pool)
      putAction (connection, localPool) = liftIO $ putResource localPool connection
      !doAction = action . fst
  bracket takeAction putAction doAction

-- Check connection with "SELECT 1", and try to reconnect
getWorkingConnection :: (HasCallStack) => Pool Connection -> IO (Connection, LocalPool Connection)
getWorkingConnection pool = do
  (connection, localPool) <- takeResource pool
  Exception.tryAny (checkPing connection) >>= \case
    Left _ ->
      destroyResource pool localPool connection
        >> logInfoIO "DB connection closed. Reconnecting..."
        >> getWorkingConnection pool
    Right _ -> pure (connection, localPool)
  where
    checkPing connection = query_ connection "SELECT 1" >>= checkResult
    checkResult results = case viaNonEmpty head (join results) of
      Just (1 :: Int) -> pass
      _ -> error "did not return 1"
