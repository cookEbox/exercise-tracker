module Model.Transitions.Planner 
  ( stepPlanner
  ) where

import Data.Map qualified as Map
import Data.Maybe (listToMaybe)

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
    updateSession = updateExercise f exerciseRowId

updatePlannerExerciseField
  :: SessionId
  -> ExerciseRowId
  -> ExerciseField
  -> String
  -> Model
  -> Model
updatePlannerExerciseField sessionId exerciseRowId field input model =
  case getExercise sessionId exerciseRowId model of
    Nothing -> model
    Just _ -> case field of
      NameField -> updatedModel
      _ -> refreshValidationError sessionId exerciseRowId field
        (validateExerciseField field input) updatedModel
  where
    updatedModel =
      updateExerciseDraft
        (updateExerciseField field input)
        sessionId
        exerciseRowId
        model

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
      { workingCopy = Map.adjust addExerciseDraft sessionId model.planner.workingCopy
      }
  }

deleteExercise :: SessionId -> ExerciseRowId -> Model -> Model
deleteExercise sessionId exerciseRowId model =
  clearExerciseValidationErrors sessionId exerciseRowId $
    model
      { planner = model.planner
          { workingCopy = Map.adjust
              (deleteExerciseDraft exerciseRowId)
              sessionId
              model.planner.workingCopy
          }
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
    hasExercises :: Session Exercise -> Bool
    hasExercises session  = not $ Map.null session.exercises
    (errors, successes) = Map.mapEitherWithKey parseSessionDraft model.planner.workingCopy
    allErrors           = concat $ Map.elems errors
    commitSessions sessions =
      let savedSessions = Map.map normaliseSession sessions
          newSessionSequence  = Map.keys $ Map.filter hasExercises savedSessions
      in model
        { programme = model.programme
            { sessions = savedSessions
            , sessionSequence = newSessionSequence
            } 
        , tracker = model.tracker
            { currentSession = 
                case model.tracker.currentSession of
                  Just sid | sid `elem` newSessionSequence -> Just sid
                  _                                        -> listToMaybe newSessionSequence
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

stepPlanner :: PlannerAction -> Model -> Transition Model [ApplicationEvent]
stepPlanner action model =
  case action of
    UpdateExerciseField sid row field input ->
      edit $ updatePlannerExerciseField sid row field input
    AddExercise sid                         -> edit $ addExercise sid
    DeleteExercise sid row                  -> edit $ deleteExercise sid row
    AddSession                              -> edit addSession
    DeleteSession sid                       -> edit $ deleteSession sid
    CancelPlan sid                          -> edit $ cancelPlan sid
    CancelAll                               -> edit cancelAll
    SaveAllPlans                            -> saveAllPlans model
  where
    edit :: (Model -> Model) -> Transition Model [ApplicationEvent]
    edit f = withoutEvents (f model)
