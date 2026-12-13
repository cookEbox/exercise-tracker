module Model.Transitions (step) where

import Data.Map qualified as Map

import Library.Logging
import Library.Transition
import Model.Types
import Model.Validation
import Model.Draft
import Model.Queries

updateExerciseDraft
  :: (ExerciseDraft -> ExerciseDraft)
  -> SessionId
  -> ExerciseRowId
  -> Model
  -> Model
updateExerciseDraft f sessionId exerciseRowId model = model
  { workingCopy = Map.adjust updateSession sessionId model.workingCopy
  }
  where
    updateSession session = session
      { exercises = Map.adjust f exerciseRowId session.exercises
      }

updateExerciseName :: String -> SessionId -> ExerciseRowId -> Model -> Model
updateExerciseName newName = updateExerciseDraft updateName
  where
    updateName exercise = exercise { nameDraft = newName }

updateExerciseSets :: String -> SessionId -> ExerciseRowId -> Model -> Model
updateExerciseSets newSets sessionId exerciseRowId model =
  case getExercise sessionId exerciseRowId model of
    Nothing -> model
    Just _ -> refreshValidationError sessionId exerciseRowId SetsField
      (parseCount newSets) updatedModel
  where
    updatedModel = updateExerciseDraft updateSets sessionId exerciseRowId model
    updateSets exercise = exercise { setsDraft = newSets }

updateExerciseReps :: String -> SessionId -> ExerciseRowId -> Model -> Model
updateExerciseReps newReps sessionId exerciseRowId model =
  case getExercise sessionId exerciseRowId model of
    Nothing -> model
    Just _ -> refreshValidationError sessionId exerciseRowId RepsField
      (parseCount newReps) updatedModel
  where
    updatedModel = updateExerciseDraft updateReps sessionId exerciseRowId model
    updateReps exercise = exercise { repsDraft = newReps }

updateExerciseIntensity :: String -> SessionId -> ExerciseRowId -> Model -> Model
updateExerciseIntensity newIntense = updateExerciseDraft updateIntense
  where
    updateIntense exercise = exercise { intensityDraft = newIntense }

savePlan :: SessionId -> Model -> Transition Model ApplicationEvent
savePlan sessionId model =
  maybe (Transition model []) saveDraft $
    Map.lookup sessionId model.workingCopy
  where
    saveDraft draft =
      case parseSessionDraft sessionId draft of
        Left errs ->
          Transition
            (foldl' recordValidationError model errs)
            (SessionSaveRejected Debug <$> errs)

        Right session ->
          Transition (commitSession session) [SessionSaved Info sessionId]

    commitSession session = clearSessionValidationErrors sessionId $
      let savedSession = normaliseSession session
      in model
        { sessions = Map.insert sessionId savedSession model.sessions
        , workingCopy = Map.insert sessionId
            (renderSessionDraft savedSession) model.workingCopy
        }

cancelPlan :: SessionId -> Model -> Model
cancelPlan sessionId model = clearSessionValidationErrors sessionId $
  case Map.lookup sessionId model.sessions of
    Nothing -> model
      { workingCopy = Map.delete sessionId model.workingCopy
      }
    Just savedSession -> model
      { workingCopy = Map.insert sessionId
          (renderSessionDraft savedSession) model.workingCopy
      }

addExercise :: SessionId -> Model -> Model
addExercise sessionId model = model
  { workingCopy = Map.adjust addToSession sessionId model.workingCopy
  }
  where
    addToSession currentSession = currentSession
      { exercises = Map.insert newSessionKey emptyExerciseDraft currentSession.exercises
      }
      where
        newSessionKey = case Map.lookupMax currentSession.exercises of
          Nothing        -> ExerciseRowId 1
          Just (rowId, _) -> ExerciseRowId (unExerciseRowId rowId + 1)

deleteExercise :: SessionId -> ExerciseRowId -> Model -> Model
deleteExercise sessionId exerciseRowId model 
  = clearExerciseValidationErrors sessionId exerciseRowId $
    model
      { workingCopy = Map.adjust deleteFromSession sessionId model.workingCopy
      }
  where
    deleteFromSession session = session
      { exercises = Map.delete exerciseRowId session.exercises
      }

addSession :: Model -> Model
addSession model
  | length (getSessionIds model) >= 26 = model
  | otherwise = model
      { workingCopy =
          Map.insert sid initialSessionDraft model.workingCopy
      , nextSessionId = SessionId (unSessionId sid + 1)
      }
  where
    sid = model.nextSessionId

step :: Action -> Model -> Transition Model ApplicationEvent
step (SavePlan sessionId) model = savePlan sessionId model
step (ChangePage page) model = withoutEvents
  model { currentView = page }
step (CancelPlan sessionId) model = withoutEvents $
  cancelPlan sessionId model
step (UpdateExerciseName sessionId exerciseRowId newName) model = withoutEvents $
  updateExerciseName newName sessionId exerciseRowId model
step (UpdateExerciseSets sessionId exerciseRowId newSets) model = withoutEvents $
  updateExerciseSets newSets sessionId exerciseRowId model
step (UpdateExerciseReps sessionId exerciseRowId newReps) model = withoutEvents $
  updateExerciseReps newReps sessionId exerciseRowId model
step (UpdateExerciseIntensity sessionId exerciseRowId newIntense) model = withoutEvents $
  updateExerciseIntensity newIntense sessionId exerciseRowId model
step (AddExercise sessionId) model = withoutEvents 
  $ addExercise sessionId model
step (DeleteExercise sessionId exerciseRowId) model = withoutEvents $ 
  deleteExercise sessionId exerciseRowId model
step AddSession model = withoutEvents $ addSession model
