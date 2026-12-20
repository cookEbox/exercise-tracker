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
  { planner = model.planner
      { workingCopy = Map.adjust updateSession sessionId model.planner.workingCopy
      }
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
updateExerciseIntensity newIntense sessionId exerciseRowId model =
  case getExercise sessionId exerciseRowId model of
    Nothing -> model
    Just _ -> refreshValidationError sessionId exerciseRowId IntensityField
      (parseIntensity newIntense) updatedModel
  where
    updatedModel = updateExerciseDraft updateIntensity sessionId exerciseRowId model
    updateIntensity exercise = exercise { intensityDraft = newIntense }

cancelPlan :: SessionId -> Model -> Model
cancelPlan sessionId model = clearSessionValidationErrors sessionId $
  case Map.lookup sessionId model.programme.sessions of
    Nothing -> model
      { planner = model.planner
          { workingCopy = Map.delete sessionId model.planner.workingCopy
          }
      }
    Just savedSession -> model
      { planner = model.planner
          { workingCopy = Map.insert sessionId
              (renderSessionDraft savedSession) model.planner.workingCopy
          }
      }

addExercise :: SessionId -> Model -> Model
addExercise sessionId model = model
  { planner = model.planner
      { workingCopy = Map.adjust addToSession sessionId model.planner.workingCopy
      }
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
      { planner = model.planner
          { workingCopy = Map.adjust deleteFromSession sessionId model.planner.workingCopy
          }
      }
  where
    deleteFromSession session = session
      { exercises = Map.delete exerciseRowId session.exercises
      }

addSession :: Model -> Model
addSession model
  | length (getSessionIds model) >= 26 = model
  | otherwise = model
      { planner = model.planner
          { workingCopy =
              Map.insert sid initialSessionDraft model.planner.workingCopy
          }
      , programme = model.programme
          { nextSessionId = SessionId (unSessionId sid + 1)
          }
      }
  where
    sid = model.programme.nextSessionId

saveAllPlans :: Model -> Transition Model [ApplicationEvent]
saveAllPlans model =
  case Map.null errors of
    False -> Transition
              (foldl' recordValidationError model allErrors)
              (SessionSaveRejected Debug <$> allErrors)
    True -> Transition (commitSessions successes) (SessionSaved Info <$> Map.keys successes)
  where
    (errors, successes) = Map.mapEitherWithKey parseSessionDraft model.planner.workingCopy
    allErrors = concat $ Map.elems errors
    commitSessions sessions =
      let savedSessions = Map.map normaliseSession sessions
      in model
        { programme = model.programme
            { sessions = savedSessions
            }
        , planner = model.planner
            { workingCopy = renderProgrammeDraft savedSessions
            , validationErrors = Map.empty
            }
        }

cancelAll :: Model -> Model
cancelAll model = model
  { planner = model.planner
      { workingCopy      = renderProgrammeDraft model.programme.sessions
      , validationErrors = Map.empty
      }
  }

deleteSession :: SessionId -> Model -> Model
deleteSession sessionId model =
  clearSessionValidationErrors sessionId $ model
    { planner = model.planner
        { workingCopy = Map.delete sessionId model.planner.workingCopy
        }
    }

step :: Action -> Model -> Transition Model [ApplicationEvent]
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
step SaveAllPlans model = saveAllPlans model
step CancelAll model = withoutEvents $ cancelAll model
step (DeleteSession sessionId) model = withoutEvents $ deleteSession sessionId model
step (ChangeTheme theme) model = withoutEvents
  model
    { preferences = model.preferences
        { selectedTheme = theme
        }
    }
