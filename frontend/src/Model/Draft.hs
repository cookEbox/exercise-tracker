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
  , updateExercise
  , updateExerciseField
  , updateIntendedExercise
  , renderExerciseOutcomeDraft
  , updateWorkoutField
  , automaticSetLimit
  , nextExerciseRowId
  , insertExerciseRow
  , addExerciseDraft
  , deleteExerciseDraft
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

updateExercise
  :: (exercise -> exercise)
  -> ExerciseRowId
  -> Session exercise
  -> Session exercise
updateExercise f exerciseRowId session = session
  { exercises = Map.adjust f exerciseRowId session.exercises
  }

updateExerciseField
  :: ExerciseField
  -> String
  -> ExerciseDraft
  -> ExerciseDraft
updateExerciseField field input exercise =
  case field of
    NameField      -> exercise { nameDraft      = input }
    SetsField      -> exercise { setsDraft      = input }
    RepsField      -> exercise { repsDraft      = input }
    IntensityField -> exercise { intensityDraft = input }

updateIntendedExercise
  :: (ExerciseDraft -> ExerciseDraft)
  -> ExerciseOutcomeDraft
  -> ExerciseOutcomeDraft
updateIntendedExercise f draft = draft
  { exerciseDraft = f draft.exerciseDraft
  }

-- A mistyped target must not allocate an unbounded number of HTML inputs.
-- Users can always add further sets manually.
automaticSetLimit :: Int
automaticSetLimit = 100

blankSetRows :: Maybe Int -> Map SetRowId SetDraft
blankSetRows Nothing = Map.empty
blankSetRows (Just count) = Map.fromDistinctAscList
  [ (SetRowId n, emptySetDraft) | n <- [1 .. min automaticSetLimit count] ]

renderExerciseOutcomeDraft :: Exercise -> ExerciseOutcomeDraft
renderExerciseOutcomeDraft exercise = emptyExerciseOutcomeDraft
  { exerciseDraft = renderExerciseDraft exercise
  , setDrafts     = blankSetRows exercise.sets
  }

-- The target controls blank rows only until the first actual set edit.
updateWorkoutField
  :: ExerciseField -> String -> ExerciseOutcomeDraft -> ExerciseOutcomeDraft
updateWorkoutField field input draft
  | field == SetsField && not draft.setsEdited =
      updated { setDrafts = either (const Map.empty) blankSetRows (parseCount input) }
  | otherwise = updated
  where
    updated = updateIntendedExercise (updateExerciseField field input) draft

nextExerciseRowId :: Session exercise -> ExerciseRowId
nextExerciseRowId session = case Map.lookupMax session.exercises of
  Nothing         -> ExerciseRowId 1
  Just (rowId, _) -> ExerciseRowId (unExerciseRowId rowId + 1)

insertExerciseRow
  :: ExerciseRowId
  -> exercise
  -> Session exercise
  -> Session exercise
insertExerciseRow row exercise session = session
  { exercises = Map.insert row exercise session.exercises
  }

addExerciseDraft :: Session ExerciseDraft -> Session ExerciseDraft
addExerciseDraft session =
  insertExerciseRow (nextExerciseRowId session) emptyExerciseDraft session

deleteExerciseDraft
  :: ExerciseRowId
  -> Session exercise
  -> Session exercise
deleteExerciseDraft row session = session
  { exercises = Map.delete row session.exercises
  }
