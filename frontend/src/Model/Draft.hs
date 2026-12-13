module Model.Draft
  ( trimEnd
  , normaliseExercise
  , normaliseSession
  , normaliseDraftSession
  , parseExerciseDraft
  , renderExerciseDraft
  , renderSessionDraft
  , renderProgrammeDraft
  , parseSessionDraft
  ) where

import Data.Char (isSpace)
import Data.Bifunctor (first)
import Data.List (dropWhileEnd)
import Data.Map (Map)
import Data.Map qualified as Map

import Model.Types
import Model.Validation (parseCount, parseIntensity)
import Data.Either (lefts)

trimEnd :: String -> String
trimEnd = dropWhileEnd isSpace

normaliseExercise :: Exercise -> Exercise
normaliseExercise exercise = exercise
  { name = trimEnd exercise.name
  }

normaliseSession :: Session Exercise -> Session Exercise
normaliseSession session = session
  { exercises = Map.filter (/= emptyExercise)
      (Map.map normaliseExercise session.exercises)
  }

normaliseDraftSession
  :: Session ExerciseDraft
  -> Session ExerciseDraft
normaliseDraftSession session = session
  { exercises = Map.filter (/= emptyExerciseDraft)
      (Map.map normaliseDraft session.exercises)
  }
  where
    normaliseDraft draft =
      draft { nameDraft = trimEnd draft.nameDraft }

parseExerciseDraft :: ExerciseDraft -> Either [ExerciseError] Exercise
parseExerciseDraft draft =
  case (parsedSets, parsedReps, parsedIntensity) of
    (Right sets, Right reps, Right intensity)
      -> Right $ save sets reps intensity
    _ -> Left errors
  where
    parsedSets = first (ExerciseError SetsField) $
      parseCount draft.setsDraft
    parsedReps = first (ExerciseError RepsField) $
      parseCount draft.repsDraft
    parsedIntensity = first (ExerciseError IntensityField) $
      parseIntensity draft.intensityDraft
    errors = lefts [() <$ parsedSets, () <$ parsedReps, () <$ parsedIntensity]
    save sets reps intensity =
      Exercise
        { name        = draft.nameDraft
        , sets        = sets
        , reps        = reps
        , intensity   = intensity
        , progression = draft.progressionDraft
        }

renderExerciseDraft :: Exercise -> ExerciseDraft
renderExerciseDraft exercise = ExerciseDraft
  { nameDraft      = exercise.name
  , setsDraft      = maybe "" show exercise.sets
  , repsDraft      = maybe "" show exercise.reps
  , intensityDraft = maybe "" show exercise.intensity
  , progressionDraft = exercise.progression
  }

renderSessionDraft :: Session Exercise -> Session ExerciseDraft
renderSessionDraft = fmap renderExerciseDraft

renderProgrammeDraft
  :: Map SessionId (Session Exercise)
  -> Map SessionId (Session ExerciseDraft)
renderProgrammeDraft = Map.map renderSessionDraft

parseSessionDraft :: SessionId -> Session ExerciseDraft -> Either [SessionError] (Session Exercise)
parseSessionDraft sessionId session =
  case Map.null errors of
    False -> Left allErrors
    True  -> Right $ Session successes
  where
    (errors, successes) = Map.mapEitherWithKey parseRow session.exercises
    allErrors = concat $ Map.elems errors
    parseRow exerciseRowId draft =
      first (fmap $ SessionError sessionId exerciseRowId)
            (parseExerciseDraft draft)
