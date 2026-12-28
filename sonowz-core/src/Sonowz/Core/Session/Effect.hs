{-# LANGUAGE TemplateHaskell #-}

module Sonowz.Core.Session.Effect
  ( Session,
    SessionKey,
    ExpirySec,
    getSession,
    setSession,
    newSession,
    runSessionToIO,
  )
where

-- This code has no usages currently :( --

import Crypto.Hash (Digest, SHA256, hash)
import Data.Fixed (Fixed (MkFixed))
import Data.HashMap.Strict qualified as HashMap
import Data.Text qualified as Text
import Data.Time.Clock (secondsToNominalDiffTime)
import Data.Time.LocalTime (LocalTime, addLocalTime, zonedTimeToLocalTime)
import Sonowz.Core.Imports
import Sonowz.Core.Time.Effect (Time, getTime, timeToIOFinal)
import System.Random (randomIO)

type SessionKey = Text -- Base64-encoded key

type ExpirySec = Int

type SessionStore v = HashMap.HashMap SessionKey (LocalTime, v)

type SessionReference v = IORef (SessionStore v)

data Session (v :: Type) m a where
  GetSession :: SessionKey -> Session v m (Maybe v)
  SetSession :: SessionKey -> ExpirySec -> v -> Session v m ()
  NewSession :: ExpirySec -> v -> Session v m SessionKey

makeSem ''Session

runSessionToIO :: (Member (Final IO) r) => Sem (Session v : r) a -> Sem r a
runSessionToIO action = do
  storeReference <- embedFinal (newIORef mempty)
  timeToIOFinal . runReader storeReference . runSessionAsReaderIORef . raiseUnder2 $ action

type ReaderIORefEffects v = '[Final IO, Time, Reader (SessionReference v)]

runSessionAsReaderIORef ::
  forall v r a. (Members (ReaderIORefEffects v) r) => Sem (Session v : r) a -> Sem r a
runSessionAsReaderIORef = interpret $ \case
  GetSession key -> maybe (pure Nothing) checkValid . HashMap.lookup key =<< askStore
  SetSession key expirySec value -> void $ HashMap.insert key <$> withExpiry expirySec value <*> askStore
  NewSession expirySec value -> do
    key <- generateKey
    void $ HashMap.insert key <$> withExpiry expirySec value <*> askStore
    pure key
  where
    askStore :: (Member (Reader (SessionReference v)) r) => Sem r (SessionStore v)
    askStore = embedFinal . readIORef =<< ask
    checkValid :: (Member Time r) => (LocalTime, v) -> Sem r (Maybe v)
    checkValid (expiry, value) = do
      currentTime <- zonedTimeToLocalTime <$> getTime
      pure $ if expiry > currentTime then Nothing else Just value
    withExpiry :: (Member Time r) => ExpirySec -> v -> Sem r (LocalTime, v)
    withExpiry expirySec value = do
      currentTime <- zonedTimeToLocalTime <$> getTime
      let expiryTime = secondsToNominalDiffTime (toFixed expirySec) `addLocalTime` currentTime
      pure (expiryTime, value)
    -- Generate 64-character key using SHA256
    generateKey :: (Member (Final IO) r) => Sem r SessionKey
    generateKey = Text.take 64 . show . sha256 . show <$> generateRandomNumber
      where
        sha256 = hash :: ByteString -> Digest SHA256
        generateRandomNumber = embedFinal randomIO :: (Member (Final IO) r) => Sem r Int64
    toFixed = MkFixed . fromIntegral
