{-# LANGUAGE TemplateHaskell #-}

module Sonowz.Core.Llm.Effect
  ( LlmRequest (..),
    LlmEnv (..),
    Llm,
    LlmException,
    generateTextWithLlm,
    generateStructuredDataWithLlm,
    runHttpGemini,
  )
where

import Data.Aeson (FromJSON, ToJSON, eitherDecode, encode)
import Data.OpenApi (ToSchema)
import Network.HTTP.Client (Request (..), RequestBody (RequestBodyLBS), parseRequest)
import Sonowz.Core.Http.Effect (Http, fetchWithRequest)
import Sonowz.Core.Imports
import Sonowz.Core.Llm.Gemini (defaultContentRequest, parseResponse, withGoogleSearchTool, withResponseSchema)
import Sonowz.Core.Llm.Gemini.Types (GenerateContentRequest)

data LlmRequest = LlmRequest
  { userPrompt :: Text,
    systemPrompt :: Maybe Text,
    enableSearch :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data LlmEnv = LlmEnv
  { apiKey :: Text,
    modelName :: Text
  }
  deriving stock (Show)

newtype LlmException = LlmException Text
  deriving stock (Show)
  deriving anyclass (Exception)

data Llm m a where
  GenerateTextWithLlm :: LlmRequest -> Llm m Text
  GenerateStructuredDataWithLlm :: (FromJSON a, ToSchema a) => Proxy a -> LlmRequest -> Llm m a

makeSem ''Llm

llmRequestToGeminiRequest :: LlmRequest -> GenerateContentRequest
llmRequestToGeminiRequest request =
  let geminiRequest = defaultContentRequest request.systemPrompt request.userPrompt
   in if request.enableSearch then withGoogleSearchTool geminiRequest else geminiRequest

runHttpGemini ::
  (Members '[Http, Reader LlmEnv, Error LlmException] r) =>
  Sem (Llm : r) a ->
  Sem r a
runHttpGemini = interpret $ \case
  GenerateTextWithLlm llmRequest -> do
    env <- ask @LlmEnv
    let requestDto = llmRequestToGeminiRequest llmRequest
    request <- fromEither $ makeGeminiRequest env.apiKey env.modelName requestDto
    response <- fetchWithRequest request
    responseDto <- mapParseException response $ eitherDecode (encodeUtf8 response)
    mapParseException response $ parseResponse responseDto
  GenerateStructuredDataWithLlm responseTypeProxy llmRequest -> do
    env <- ask @LlmEnv
    let requestDto = withResponseSchema responseTypeProxy $ llmRequestToGeminiRequest llmRequest
    request <- fromEither $ makeGeminiRequest env.apiKey env.modelName requestDto
    response <- fetchWithRequest request
    responseDto <- mapParseException response $ eitherDecode (encodeUtf8 response)
    jsonText <- mapParseException response $ parseResponse responseDto
    mapParseException response $ eitherDecode (encodeUtf8 jsonText)
  where
    mapParseException :: (ToText a, Member (Error LlmException) r) => Text -> Either a b -> Sem r b
    mapParseException response = \case
      Left errorMessage -> throw $ LlmException $ "Failed to parse Gemini response: " <> toText errorMessage <> " | Response text: " <> response
      Right value -> pure value

makeGeminiRequest :: Text -> Text -> GenerateContentRequest -> Either LlmException Request
makeGeminiRequest apiKey model bodyDto = do
  let urlString = "https://generativelanguage.googleapis.com/v1beta/models/" <> model <> ":generateContent?key=" <> apiKey
  baseRequest <- first (const $ LlmException "Failed to parse Gemini API URL") (parseRequest (toString urlString))
  pure
    $ baseRequest
      { method = "POST",
        requestHeaders =
          [ ("Content-Type", "application/json")
          ],
        requestBody = RequestBodyLBS (encode bodyDto)
      }
