module Sonowz.NewsCombinator.News.Notification
  ( createNotification,
  )
where

import Control.Exception.Safe qualified as Exception
import Sonowz.Core.DB.Pool (DBEffects, withDBConn)
import Sonowz.Core.DB.Utils (DatabaseException (..))
import Sonowz.NewsCombinator.Imports
import Sonowz.NewsCombinator.News.Types (LlmEvaluationResult (..), NewsArticle (..))
import Sonowz.NewsCombinator.Rule.Types (NewsScrapRule (..))
import Sonowz.Noti.Notification.DB.Queries (insertNotification)
import Sonowz.Noti.Notification.Types
  ( Notification (..),
    NotificationBody (HTMLBody),
    NotificationType (Email),
  )

createNotification :: (Members DBEffects r) => NewsScrapRule -> LlmEvaluationResult -> Sem r Notification
createNotification rule evaluationResult = withDBConn $ \connection -> do
  maybeCreated <- liftIO $ insertNotification connection (makeNotification rule evaluationResult)
  case maybeCreated of
    Just notification -> pure notification
    Nothing -> liftIO $ Exception.throw (DatabaseException "Could not insert notification!")

makeNotification :: NewsScrapRule -> LlmEvaluationResult -> Notification
makeNotification rule evaluationResult = Notification Email notificationTitle body Nothing
  where
    notificationTitle =
      if rule.isOneTimeRule
        then "[News Combinator] Match found for: \"" <> rule.description <> "\""
        else "[News Combinator] News update: \"" <> rule.description <> "\""
    body =
      HTMLBody ("<p>" <> evaluationResult.summary <> "</p>")
        <> if null evaluationResult.matchedArticles
          then HTMLBody ""
          else HTMLBody "<ul>" <> foldMap articleToBody evaluationResult.matchedArticles <> HTMLBody "</ul>"
    articleToBody :: NewsArticle -> NotificationBody
    articleToBody article =
      HTMLBody $ "<li><a href=\"" <> article.link <> "\">" <> article.title <> "</a> (" <> show article.publishedAt <> ")</li>"
