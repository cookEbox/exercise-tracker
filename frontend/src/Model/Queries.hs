module Model.Queries
  ( getSession
  , getSavedSession
  , getExercise
  , getExerciseName
  , getExerciseSets
  , getExerciseReps
  , getExerciseIntensity
  , hasUnsavedChanges
  , canRevertSession
  , hasProgrammeChanges
  , canRevertProgramme
  , getExerciseRows
  , getSessionIds
  , getTrackerSession
  ) where

import Control.Applicative
import Data.Map qualified as Map

import Model.Types
import Model.Draft

getSavedSession :: SessionId -> Model -> Maybe (Session Exercise)
getSavedSession sessionId model =
  Map.lookup sessionId model.programme.sessions

getSession :: SessionId -> Model -> Maybe (Session ExerciseDraft)
getSession sessionId model =
  Map.lookup sessionId model.planner.workingCopy

getExercise :: SessionId -> ExerciseRowId -> Model -> Maybe ExerciseDraft
getExercise sessionId exerciseRowId model =
  getSession sessionId model >>= Map.lookup exerciseRowId . exercises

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

hasUnsavedChanges :: Model -> SessionId -> Bool
hasUnsavedChanges model sessionId  = case
  (getSavedSession sessionId model, getSession sessionId model) of
    (Nothing, Nothing) -> False
    (Just _, Nothing)   -> True
    (Nothing, Just _)   -> True
    (Just saved, Just working) ->
      normaliseDraftSession working
        /= normaliseDraftSession (renderSessionDraft saved)

canRevertSession :: Model -> SessionId -> Bool
canRevertSession model sessionId = case
  (getSavedSession sessionId model, getSession sessionId model) of
    (Nothing, Nothing) -> False
    (Just _, Nothing)   -> True
    (Nothing, Just _)   -> True
    (Just saved, Just working) ->
      working /= renderSessionDraft saved

hasProgrammeChanges :: Model -> Bool
hasProgrammeChanges model =
  Map.map normaliseDraftSession (renderProgrammeDraft model.programme.sessions)
    /= Map.map normaliseDraftSession model.planner.workingCopy

canRevertProgramme :: Model -> Bool
canRevertProgramme model =
  model.planner.workingCopy /= renderProgrammeDraft model.programme.sessions

getExerciseRows :: SessionId -> Model -> [ExerciseRowId]
getExerciseRows sessionId model =
  maybe [] (Map.keys . exercises) (getSession sessionId model)

getSessionIds :: Model -> [SessionId]
getSessionIds model = Map.keys model.planner.workingCopy

getTrackerSession :: Model -> Maybe (Session ExerciseDraft)
getTrackerSession model = model.tracker.workoutInProgress <|> savedSessionDraft
  where 
    savedSessionDraft = do
        sid     <- model.tracker.currentSession
        session <- getSavedSession sid model
        pure $ renderSessionDraft session
