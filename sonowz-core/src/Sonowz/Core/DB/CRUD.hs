{-# LANGUAGE Arrows #-}

module Sonowz.Core.DB.CRUD
  ( create,
    read,
    update,
    delete,
    list,
    getCRUDQueries,
    CRUDQueries (..),
  )
where

import Control.Arrow (returnA)
import Data.Profunctor (Profunctor (lmap, rmap))
import Data.Profunctor.Product.Default (Default)
import Database.PostgreSQL.Simple (Connection, withTransaction)
import Opaleye
import Sonowz.Core.DB.Entity (Entity (EntityId, entityIdField, entityToFields))
import Sonowz.Core.DB.Utils (AlternativeUpdater, updateAlternative)
import Sonowz.Core.Imports

data CRUDQueries uid writeDto dto = CRUDQueries
  { crudList :: Connection -> IO [dto],
    crudRead :: Connection -> uid -> IO (Maybe dto),
    crudCreate :: Connection -> writeDto -> IO (Maybe dto),
    crudUpdate :: Connection -> uid -> writeDto -> IO (Maybe dto),
    crudDelete :: Connection -> uid -> IO Bool
  }

-- Use Profunctor to compose 'mapper' with CRUDQueries
instance Profunctor (CRUDQueries uid) where
  lmap :: (model -> writeDto) -> CRUDQueries uid writeDto dto -> CRUDQueries uid model dto
  lmap f queries =
    queries
      { crudCreate = \connection writeDto -> queries.crudCreate connection (f writeDto),
        crudUpdate = \connection uid writeDto -> queries.crudUpdate connection uid (f writeDto)
      }
  rmap :: (dto -> model) -> CRUDQueries uid writeDto dto -> CRUDQueries uid writeDto model
  rmap f queries =
    queries
      { crudList = \connection -> f <<$>> queries.crudList connection,
        crudRead = \connection uid -> f <<$>> queries.crudRead connection uid,
        crudCreate = \connection writeDto -> f <<$>> queries.crudCreate connection writeDto,
        crudUpdate = \connection uid writeDto -> f <<$>> queries.crudUpdate connection uid writeDto
      }

-- Utility function for generating all CRUD queries
getCRUDQueries ::
  ( Entity r,
    Default FromFields r dto,
    Default ToFields writeDto w,
    Default Unpackspec r r,
    Default Updater r w,
    Default AlternativeUpdater w w
  ) =>
  Table w r ->
  CRUDQueries (EntityId r) writeDto dto
getCRUDQueries table =
  CRUDQueries
    (list table)
    (read table)
    (create table)
    (update table)
    (delete table)

qSelectByUid ::
  forall w r.
  (Entity r, Default Unpackspec r r) =>
  Table w r ->
  EntityId r ->
  Select r
qSelectByUid table uid = proc () -> do
  selected <- selectTable table -< ()
  restrict -< entityIdField selected .== entityToFields (Proxy @r) uid
  returnA -< selected

list ::
  (HasCallStack, Default FromFields r dto, Default Unpackspec r r) =>
  Table w r ->
  Connection ->
  IO [dto]
list table connection = withTransaction connection $ runSelect connection (selectTable table)

read ::
  ( HasCallStack,
    Entity r,
    Default FromFields r dto,
    Default Unpackspec r r
  ) =>
  Table w r ->
  Connection ->
  EntityId r ->
  IO (Maybe dto)
read table connection uid = withTransaction connection $ oneListToMaybe <$> runSelect connection query
  where
    query = qSelectByUid table uid

create ::
  (HasCallStack, Default FromFields r dto, Default ToFields writeDto w, Default Unpackspec r r) =>
  Table w r ->
  Connection ->
  writeDto ->
  IO (Maybe dto)
create table connection item = withTransaction connection $ oneListToMaybe <$> runInsert connection query
  where
    query =
      Insert
        { iTable = table,
          iRows = [toFields item],
          iReturning = rReturning id,
          iOnConflict = Nothing -- Raises exception when conflict
        }

update ::
  forall w r dto writeDto.
  ( HasCallStack,
    Entity r,
    Default FromFields r dto,
    Default ToFields writeDto w,
    Default Unpackspec r r,
    Default Updater r w,
    Default AlternativeUpdater w w
  ) =>
  Table w r ->
  Connection ->
  EntityId r ->
  writeDto ->
  IO (Maybe dto)
update table connection uid item = withTransaction connection $ do
  (targetCount :: Int64) <-
    unsafeHead <<$>> runSelect connection $ countRows $ qSelectByUid table uid
  guard (targetCount == 1) -- Raises exception when update target is not one row
  oneListToMaybe <$> runUpdate connection query
  where
    query =
      Update
        { uTable = table,
          uUpdateWith = updateAlternative (toFields item),
          uWhere = \row -> entityIdField row .== entityToFields (Proxy @r) uid,
          uReturning = rReturning id
        }

delete ::
  forall w r.
  (HasCallStack, Entity r, Default Unpackspec r r) =>
  Table w r ->
  Connection ->
  EntityId r ->
  IO Bool
delete table connection uid = withTransaction connection $ do
  (targetCount :: Int64) <-
    unsafeHead <<$>> runSelect connection $ countRows $ qSelectByUid table uid
  guard (targetCount == 1) -- Raises exception when delete target is not one row
  (== 1) <$> runDelete connection query
  where
    query =
      Delete {dTable = table, dWhere = \row -> entityIdField row .== entityToFields (Proxy @r) uid, dReturning = rCount}

oneListToMaybe :: [a] -> Maybe a
oneListToMaybe [x] = Just x
oneListToMaybe _ = Nothing

unsafeHead :: [a] -> a
unsafeHead = fromMaybe (error "List is empty!") . viaNonEmpty head
