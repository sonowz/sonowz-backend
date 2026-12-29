{-# LANGUAGE QuasiQuotes #-}

module Sonowz.StockNoti.Stock.DataSource.AlphaVantage
  ( runStockDataSourceAlphaVantage,
  )
where

import Control.Exception.Safe qualified as Exception
import Data.Aeson
  ( FromJSON (..),
    Key,
    Object,
    eitherDecode,
    withObject,
    (.:),
    (.:?),
  )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (keys)
import Data.Aeson.Types (Parser)
import Data.ByteString (isInfixOf)
import Data.Time (UTCTime (..), secondsToDiffTime)
import Data.Time.Calendar (Day)
import Relude.Extra (un)
import Sonowz.Core.Exception.Types (NotImplementedException (..), ParseException (..))
import Sonowz.Core.Http.Effect (Http, HttpException, fetchURL, runHttpIO)
import Sonowz.StockNoti.Imports
import Sonowz.StockNoti.Stock.DataSource.Effect (StockDataSource (..))
import Sonowz.StockNoti.Stock.Types (StockPrice (..), StockSymbol (..), StockTimeSeries (..))
import URI.ByteString (Query (..), URIRef (uriQuery))
import URI.ByteString.QQ (uri)

runStockDataSourceAlphaVantage :: (Members (Embed IO : Error ParseException : StdEff) r) => Sem (StockDataSource : r) a -> Sem r a
runStockDataSourceAlphaVantage =
  mapError @HttpException (ParseException . toText . displayException)
    . runHttpIO
    . reinterpret2
      ( \case
          FetchYearStockPrices _ -> liftIO $ Exception.throw (NotImplemented "year API does not exist")
          FetchMonthStockPrices symbol -> coerce <$> fetchTimeSeries "MONTHLY" symbol
          FetchWeekStockPrices symbol -> coerce <$> fetchTimeSeries "WEEKLY" symbol
          FetchDayStockPrices symbol -> coerce <$> fetchTimeSeries "DAILY" symbol
          FetchHourStockPrices _ -> liftIO $ Exception.throw (NotImplemented "hour is not implemented yet")
      )

fetchTimeSeries :: (Members (Http : Error ParseException : StdEff) r, HasCallStack) => Text -> StockSymbol -> Sem r (StockTimeSeries tu)
fetchTimeSeries apiTimeUnit symbol = do
  logDebug $ "Started fetching stock time series from AlphaVantage (" <> show symbol <> ")"
  decoded <- eitherDecode . encodeUtf8 <$> fetchURL url
  timeSeries <- mapToStockTimeSeries <$> handleEither decoded
  logDebug $ "Fetched count: " <> (show . length) timeSeries.prices <> "."
  pure timeSeries
  where
    url = [uri|https://www.alphavantage.co/query|] {uriQuery = queryParams}
    queryParams =
      Query
        [ ("function", "TIME_SERIES_" <> encodeUtf8 apiTimeUnit),
          ("symbol", encodeUtf8 $ un @Text symbol),
          ("datatype", "json"),
          ("apikey", "3IRIGGU7NXGC9P6E")
        ]
    handleEither = fromEither . first (ParseException . toText)

-- JSON response parsing --

data APIResponse = APIResponse
  { metadata :: APIResponseMeta,
    timeSeries :: [APIResponseTimeSeries]
  }
  deriving stock (Show, Generic)

data APIResponseMeta = APIResponseMeta
  { information :: Text,
    stockSymbol :: StockSymbol,
    lastRefreshed :: Day,
    outputSize :: Maybe Text,
    timeZone :: Maybe Text
  }
  deriving stock (Show, Generic)

data APIResponseTimeSeries = APIResponseTimeSeries
  { time :: UTCTime,
    open :: Double,
    high :: Double,
    low :: Double,
    close :: Double,
    volume :: Double
  }
  deriving stock (Show, Generic)

deriving stock instance Generic StockSymbol

deriving via Text instance FromJSON StockSymbol

instance FromJSON APIResponse where
  parseJSON = withObject "APIResponse" $ \obj -> do
    metadata <- obj .: "Meta Data"
    let maybeKey = find (\key -> "Time Series" `isInfixOf` show key) (keys obj)
    timeSeriesValue <- case maybeKey of
      Just key -> obj .: key
      Nothing -> fail "Time Series not found"
    timeSeries <- withObject "Time Series Object" parseTimeSeries timeSeriesValue
    pure $ APIResponse metadata timeSeries
    where
      parseTimeSeries :: Object -> Parser [APIResponseTimeSeries]
      parseTimeSeries obj = traverse parseTimeSeriesItem (keys obj)
        where
          parseTimeSeriesItem timeKey = do
            time <- parseTime timeKey
            ($ time) <$> obj .: timeKey
      parseTime :: Key -> Parser UTCTime
      parseTime (Key.toString -> key) = fromUTCTime <|> fromDay <|> fail key
        where
          fromUTCTime = whenNothing (readMaybe @UTCTime key) (fail "")
          fromDay = whenNothing (toUTCTime <$> readMaybe @Day key) (fail "")
      toUTCTime :: Day -> UTCTime
      toUTCTime day = UTCTime day (secondsToDiffTime 0)

instance FromJSON APIResponseMeta where
  parseJSON = withObject "APIResponseMeta" $ \obj -> do
    information <- obj .: "1. Information"
    stockSymbol <- obj .: "2. Symbol"
    lastRefreshed <- obj .: "3. Last Refreshed"
    outputSize <- obj .:? "4. Output Size"
    timeZone <- obj .:? "5. Time Zone"
    pure $ APIResponseMeta information stockSymbol lastRefreshed outputSize timeZone

instance FromJSON (UTCTime -> APIResponseTimeSeries) where
  parseJSON = withObject "APIResponseTimeSeries" $ \obj -> do
    open <- obj .: "1. open" >>= readDouble
    high <- obj .: "2. high" >>= readDouble
    low <- obj .: "3. low" >>= readDouble
    close <- obj .: "4. close" >>= readDouble
    volume <- obj .: "5. volume" >>= readDouble
    pure $ \time -> APIResponseTimeSeries time open high low close volume
    where
      readDouble :: String -> Parser Double
      readDouble string = whenNothing (readMaybe string) (fail string)

mapToStockTimeSeries :: APIResponse -> StockTimeSeries tu
mapToStockTimeSeries (APIResponse metadata timeSeries) =
  StockTimeSeries
    { symbol = metadata.stockSymbol,
      name = un metadata.stockSymbol,
      prices = mapToTimeSeries <$> timeSeries
    }

mapToTimeSeries :: APIResponseTimeSeries -> StockPrice tu
mapToTimeSeries (APIResponseTimeSeries time open _ _ close volume) = StockPrice time open close volume
