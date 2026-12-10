module Model.Draft
  ( trimEnd
  , normaliseExercise
  , normaliseSession
  , normaliseDraftSession
  , parseExerciseDraft
  , renderExerciseDraft
  , parseSessionDraft
  ) where

import Data.Char (isSpace)
import Data.Bifunctor (first)
import Data.List (dropWhileEnd)
import Data.Map qualified as Map
import Text.Read (readMaybe)

import Model.Types
import Model.Validation (parseCount)

trimEnd :: String -> String
trimEnd = dropWhileEnd isSpace

normaliseExercise :: Exercise -> Exercise
normaliseExercise exercise = exercise
  { name = trimEnd exercise.name
  }

normaliseSession :: Session Exercise -> Session Exercise
normaliseSession session = session
  { exercises =
      Map.filter (/= emptyExercise)
        (Map.map normaliseExercise session.exercises)
  }

normaliseDraftSession
  :: Session ExerciseDraft
  -> Session ExerciseDraft
normaliseDraftSession session = session
  { exercises =
      Map.filter (/= emptyExerciseDraft)
        (Map.map normaliseDraft session.exercises)
  }
  where
    normaliseDraft draft =
      draft { nameDraft = trimEnd draft.nameDraft }

parseExerciseDraft :: ExerciseDraft -> Either ExerciseError Exercise
parseExerciseDraft draft = do
  parsedSets <- first (ExerciseError SetsField) $
    parseCount draft.setsDraft
  parsedReps <- first (ExerciseError RepsField) $
    parseCount draft.repsDraft

  pure Exercise
    { name        = draft.nameDraft
    , sets        = parsedSets
    , reps         = parsedReps
    , intensity   = readMaybe draft.intensityDraft
    , progression = Nothing
    }

renderExerciseDraft :: Exercise -> ExerciseDraft
renderExerciseDraft exercise = ExerciseDraft
  { nameDraft      = exercise.name
  , setsDraft      = maybe "" show exercise.sets
  , repsDraft      = maybe "" show exercise.reps
  , intensityDraft = maybe "" show exercise.intensity
  }

parseSessionDraft :: SessionId -> Session ExerciseDraft -> Either SessionError (Session Exercise)
parseSessionDraft sessionId session = Session <$> Map.traverseWithKey parseRow session.exercises
  where
    parseRow exerciseRowId draft =
      first (SessionError sessionId exerciseRowId) (parseExerciseDraft draft)
