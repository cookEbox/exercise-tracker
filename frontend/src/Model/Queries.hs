module Model.Queries
  ( getSession
  , getExercise
  , getExerciseName
  , getExerciseSets
  , getExerciseReps
  , getExerciseIntensity
  , hasUnsavedChanges
  , hasWorkingCopy
  , unsavedPlans
  , getExerciseRows
  , getSessionIds
  ) where

import Data.Map qualified as Map
import Data.Set qualified as Set

import Model.Types
import Model.Draft

getSavedSession :: SessionId -> Model -> Session Exercise
getSavedSession sessionId model =
  Map.findWithDefault emptySession sessionId model.sessions

getSession :: SessionId -> Model -> Session ExerciseDraft
getSession sessionId model =
  Map.findWithDefault savedDraft sessionId model.workingCopy
  where
    savedDraft = maybe initialSessionDraft
      (fmap renderExerciseDraft)
      (Map.lookup sessionId model.sessions)

getExercise :: SessionId -> ExerciseRowId -> Model -> Maybe ExerciseDraft
getExercise sessionId exerciseRowId model =
  Map.lookup exerciseRowId (getSession sessionId model).exercises

getExerciseField
  :: (ExerciseDraft -> String)
  -> SessionId
  -> ExerciseRowId
  -> Model
  -> String
getExerciseField f sessionId exerciseRowId model =
  maybe "" f (getExercise sessionId exerciseRowId model)

getExerciseSets :: SessionId -> ExerciseRowId -> Model -> String
getExerciseSets = getExerciseField setsDraft

getExerciseReps :: SessionId -> ExerciseRowId -> Model -> String
getExerciseReps = getExerciseField repsDraft

getExerciseIntensity :: SessionId -> ExerciseRowId -> Model -> String
getExerciseIntensity = getExerciseField intensityDraft

getExerciseName :: SessionId -> ExerciseRowId -> Model -> String
getExerciseName = getExerciseField nameDraft

hasUnsavedChanges :: SessionId -> Model -> Bool
hasUnsavedChanges sessionId model =
  normaliseDraftSession (getSession sessionId model)
    /= normaliseDraftSession savedDraft
  where
    savedDraft = renderExerciseDraft <$> getSavedSession sessionId model

hasWorkingCopy :: SessionId -> Model -> Bool
hasWorkingCopy sessionId model =
  Map.member sessionId model.workingCopy

unsavedPlans :: Model -> [SessionId]
unsavedPlans model =
  filter
    (\sessionId -> hasUnsavedChanges sessionId model)
    (Map.keys model.workingCopy)

getExerciseRows :: SessionId -> Model -> [ExerciseRowId]
getExerciseRows sessionId model =
  Map.keys (getSession sessionId model).exercises

getSessionIds :: Model -> [SessionId]
getSessionIds model = Set.toAscList $
     Set.singleton defaultSessionId
  <> Map.keysSet model.sessions
  <> Map.keysSet model.workingCopy
