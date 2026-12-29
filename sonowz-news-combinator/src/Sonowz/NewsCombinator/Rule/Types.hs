module Sonowz.NewsCombinator.Rule.Types
  ( ConfidenceLevel (..),
    NewsScrapRule (..),
    oneTimeRule,
    permanentRule,
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Sonowz.Core.DB.Field (Uid)
import Sonowz.NewsCombinator.Imports

data ConfidenceLevel = Rumor | Official
  deriving stock (Show, Read, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data NewsScrapRule = NewsScrapRule
  { uid :: Maybe Uid,
    description :: Text,
    confidenceLevel :: ConfidenceLevel,
    isEnabled :: Bool,
    isOneTimeRule :: Bool
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

oneTimeRule :: Text -> ConfidenceLevel -> NewsScrapRule
oneTimeRule description confidenceLevel =
  NewsScrapRule
    { uid = Nothing,
      description = description,
      confidenceLevel = confidenceLevel,
      isEnabled = True,
      isOneTimeRule = True
    }

permanentRule :: Text -> ConfidenceLevel -> NewsScrapRule
permanentRule description confidenceLevel =
  NewsScrapRule
    { uid = Nothing,
      description = description,
      confidenceLevel = confidenceLevel,
      isEnabled = True,
      isOneTimeRule = False
    }
