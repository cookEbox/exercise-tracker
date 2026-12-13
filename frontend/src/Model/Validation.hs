module Model.Validation
  ( parseCount
  , recordValidationError
  , getValidationError
  , refreshValidationError
  , clearSessionValidationErrors
  , clearExerciseValidationErrors
  , parseIntensity
  ) where

import Data.Char (isSpace)
import Data.Map qualified as Map
import Text.Read (readMaybe)

import Model.Types

parseCount :: String -> Either ValidationError (Maybe Int)
parseCount input
  | all isSpace input = Right Nothing
  | otherwise =
      case readMaybe input of
        Nothing -> Left InvalidNumber
        Just n
          | n <= 0                          -> Left MustBePositive
          | n > toInteger (maxBound :: Int) -> Left OutOfRange
          | otherwise                       -> Right . Just $ fromInteger n

recordValidationError :: Model -> SessionError -> Model
recordValidationError model err = model
  { validationErrors =
      Map.insert key err.exerciseError.reason model.validationErrors
  }
  where
    key =
      ( err.sessionId
      , err.rowNumber
      , err.exerciseError.field
      )

getValidationError
  :: SessionId
  -> ExerciseRowId
  -> ExerciseField
  -> Model
  -> Maybe ValidationError
getValidationError sessionId exerciseRowId field model =
  Map.lookup (sessionId, exerciseRowId, field) model.validationErrors

refreshValidationError
  :: SessionId
  -> ExerciseRowId
  -> ExerciseField
  -> Either ValidationError a
  -> Model
  -> Model
refreshValidationError sessionId exerciseRowId field result model = model
  { validationErrors =
      Map.update refresh key model.validationErrors
  }
  where
    key = (sessionId, exerciseRowId, field)
    refresh _ = case result of
      Left err -> Just err
      Right _  -> Nothing

clearSessionValidationErrors :: SessionId -> Model -> Model
clearSessionValidationErrors sessionId model = model
  { validationErrors =
      Map.filterWithKey keepError model.validationErrors
  }
  where
    keepError (storedSessionId, _, _) _ = storedSessionId /= sessionId

clearExerciseValidationErrors :: SessionId -> ExerciseRowId -> Model -> Model
clearExerciseValidationErrors sessionId exerciseRowId model = model
  { validationErrors =
      Map.filterWithKey keepError model.validationErrors
  }
  where
    keepError (storedSessionId, storedExerciseRowId, _ ) _ =
      not (storedSessionId == sessionId && storedExerciseRowId == exerciseRowId)

parseIntensity :: String -> Either ValidationError (Maybe Double)
parseIntensity input
  | all isSpace input = Right Nothing
  | otherwise =
      case readMaybe input of
        Nothing -> Left InvalidNumber
        Just n
          | isNaN n      -> Left InvalidNumber
          | isInfinite n -> Left OutOfRange
          | otherwise    -> Right (Just n)
