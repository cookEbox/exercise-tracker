module Model.Validation
  ( parseCount
  , recordValidationError
  , getValidationError
  , refreshValidationError
  , clearSessionValidationErrors
  , clearExerciseValidationErrors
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

recordValidationError :: SessionError -> Model -> Model
recordValidationError err model = model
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
  :: Char
  -> Int
  -> ExerciseField
  -> Model
  -> Maybe ValidationError
getValidationError char num field model =
  Map.lookup (char, num, field) model.validationErrors

refreshValidationError
  :: Char
  -> Int
  -> ExerciseField
  -> Either ValidationError a
  -> Model
  -> Model
refreshValidationError char num field result model = model
  { validationErrors =
      Map.update refresh key model.validationErrors
  }
  where
    key = (char, num, field)
    refresh _ = case result of
      Left err -> Just err
      Right _  -> Nothing

clearSessionValidationErrors :: Char -> Model -> Model
clearSessionValidationErrors char model = model
  { validationErrors =
      Map.filterWithKey keepError model.validationErrors
  }
  where
    keepError (sessionChar, _, _) _ = sessionChar /= char

clearExerciseValidationErrors :: Char -> Int -> Model -> Model
clearExerciseValidationErrors char row model = model
  { validationErrors =
      Map.filterWithKey keepError model.validationErrors
  }
  where
    keepError (sessionChar, sessionRow, _ ) _ =
      not (sessionChar == char && sessionRow == row)
