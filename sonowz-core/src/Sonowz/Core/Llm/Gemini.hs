module Sonowz.Core.Llm.Gemini
  ( defaultContentRequest,
    withGoogleSearchTool,
    withResponseSchema,
    googleSearchTool,
    parseResponse,
  )
where

import Data.Aeson (Value (..), toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (emptyObject)
import Data.HashMap.Strict.InsOrd qualified as InsertOrderedMap
import Data.OpenApi (NamedSchema (..), ToSchema, declareNamedSchema)
import Data.OpenApi.Declare (runDeclare)
import Data.Text qualified as Text
import Sonowz.Core.Imports
import Sonowz.Core.Llm.Gemini.Types

defaultContentRequest :: Maybe Text -> Text -> GenerateContentRequest
defaultContentRequest systemPrompt userPrompt =
  GenerateContentRequest
    { contents = [textContent userPrompt],
      tools = Nothing,
      toolConfig = Nothing,
      safetySettings = Just defaultSafetySettings,
      systemInstruction = fmap textContent systemPrompt,
      generationConfig = Just defaultGenerationConfig,
      cachedContent = Nothing,
      serviceTier = Nothing,
      store = Nothing
    }
  where
    textContent :: Text -> Content
    textContent textValue =
      Content
        { parts =
            [ Part
                { text = Just textValue,
                  functionCall = Nothing,
                  functionResponse = Nothing,
                  fileData = Nothing,
                  thought = Nothing
                }
            ],
          role = Nothing
        }

defaultSafetySettings :: [SafetySetting]
defaultSafetySettings = toBlockNone <$> validCategories
  where
    toBlockNone category = SafetySetting category BlockNone
    validCategories = filter (/= HarmCategoryUnspecified) (enumFromTo minBound maxBound)

defaultGenerationConfig :: GenerationConfig
defaultGenerationConfig =
  GenerationConfig
    { temperature = Nothing,
      topP = Nothing,
      topK = Nothing,
      candidateCount = Nothing,
      maxOutputTokens = Nothing,
      stopSequences = Nothing,
      responseMimeType = Nothing,
      responseSchema = Nothing,
      responseModalities = Nothing,
      seed = Nothing,
      presencePenalty = Nothing,
      frequencyPenalty = Nothing,
      responseLogprobs = Nothing,
      logprobs = Nothing,
      thinkingConfig = Nothing,
      speechConfig = Nothing,
      imageConfig = Nothing,
      mediaResolution = Nothing,
      enableEnhancedCivicAnswers = Nothing,
      enableAffectiveDialog = Nothing,
      responseFormat = Nothing,
      translationConfig = Nothing
    }

withGoogleSearchTool :: GenerateContentRequest -> GenerateContentRequest
withGoogleSearchTool request =
  request
    { tools = Just [googleSearchTool]
    }

googleSearchTool :: Tool
googleSearchTool =
  Tool
    { functionDeclarations = Nothing,
      codeExecution = Nothing,
      googleSearch = Just emptyObject
    }

withResponseSchema :: forall a. (ToSchema a) => Proxy a -> GenerateContentRequest -> GenerateContentRequest
withResponseSchema proxy request =
  request
    { generationConfig = Just newGenerationConfig
    }
  where
    formatConfig =
      ResponseFormatConfig
        { text = Just textFormat,
          audio = Nothing,
          image = Nothing
        }
    textFormat =
      TextResponseFormat
        { mimeType = Just ApplicationJson,
          schema = Just (inlineSchema proxy)
        }
    newGenerationConfig =
      (request.generationConfig ?: defaultGenerationConfig)
        { responseFormat = Just formatConfig
        }

-- Gemini API requires response schemas to be fully inlined without any '$ref' pointers.
inlineSchema :: forall a. (ToSchema a) => Proxy a -> Value
inlineSchema proxy = dereferenceValue definitionsMap rootValue
  where
    (definitions, namedSchema) = runDeclare (declareNamedSchema proxy) mempty
    definitionsMap = KeyMap.fromList [(Key.fromText key, toJSON value) | (key, value) <- InsertOrderedMap.toList definitions]
    rootValue = toJSON namedSchema._namedSchemaSchema

dereferenceValue :: KeyMap.KeyMap Value -> Value -> Value
dereferenceValue definitionsMap = dereferenceNode
  where
    dereferenceNode (Object keyValues)
      | Just (String reference) <- KeyMap.lookup "$ref" keyValues =
          let referenceName = case Text.splitOn "/" reference of
                [] -> reference
                segments -> viaNonEmpty last segments ?: reference
           in case KeyMap.lookup (Key.fromText referenceName) definitionsMap of
                Just resolved -> dereferenceNode resolved
                Nothing -> Object (KeyMap.map dereferenceNode keyValues)
      | otherwise = Object (KeyMap.map dereferenceNode keyValues)
    dereferenceNode (Array array) = Array (fmap dereferenceNode array)
    dereferenceNode other = other

parseCandidate :: Candidate -> Either Text Text
parseCandidate candidate =
  case candidate.content of
    Just content ->
      let texts = mapMaybe (.text) content.parts
       in if null texts then Left "No text found in candidate" else Right (Text.concat texts)
    Nothing -> Left "Invalid candidate format"

parseResponse :: GenerateContentResponse -> Either Text Text
parseResponse response =
  case response.candidates of
    Just (candidate : _) -> parseCandidate candidate
    _ -> Left "No candidates in response"
