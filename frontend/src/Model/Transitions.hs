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
  -> Char
  -> Int
  -> Model
  -> Model
updateExerciseDraft f char num model = model
  { workingCopy = Map.insert char updatedSession model.workingCopy
  }
  where
    session         = getSession char model
    exercise        = Map.findWithDefault emptyExerciseDraft num session.exercises
    updatedExercise = f exercise
    updatedSession  = session
      { exercises = Map.insert num updatedExercise session.exercises
      }

updateExerciseName :: String -> Char -> Int -> Model -> Model
updateExerciseName newName = updateExerciseDraft updateName
  where
    updateName exercise = exercise { nameDraft = newName }

updateExerciseSets :: String -> Char -> Int -> Model -> Model
updateExerciseSets newSets char num model =
  refreshValidationError char num SetsField (parseCount newSets) updatedModel
  where
    updatedModel = updateExerciseDraft updateSets char num model
    updateSets exercise = exercise { setsDraft = newSets }

updateExerciseReps :: String -> Char -> Int -> Model -> Model
updateExerciseReps newReps char num model =
  refreshValidationError char num RepsField (parseCount newReps) updatedModel
  where
    updatedModel = updateExerciseDraft updateReps char num model
    updateReps exercise = exercise { repsDraft = newReps }

updateExerciseIntensity :: String -> Char -> Int -> Model -> Model
updateExerciseIntensity newIntense = updateExerciseDraft updateIntense
  where
    updateIntense exercise = exercise { intensityDraft = newIntense }

savePlan :: Char -> Model -> Transition Model ApplicationEvent
savePlan char model =
  maybe (Transition model []) saveDraft $
    Map.lookup char model.workingCopy
  where
    saveDraft draft =
      case parseSessionDraft char draft of
        Left err ->
          Transition
            (recordValidationError err model)
            [SessionSaveRejected Debug err]

        Right session ->
          Transition (commitSession session) [SessionSaved Info char]

    commitSession session = clearSessionValidationErrors char $
      model
        { sessions = Map.insert char
            (normaliseSession session) model.sessions
        , workingCopy = Map.delete char model.workingCopy
        }

cancelPlan :: Char -> Model -> Model
cancelPlan char model = clearSessionValidationErrors char $
  model
    { workingCopy = Map.delete char model.workingCopy
    }

addExercise :: Char -> Model -> Model
addExercise char model = model
  { workingCopy = Map.insert char newSession model.workingCopy
  }
  where
    currentSession = getSession char model
    newSessionKey = case Map.lookupMax currentSession.exercises of
      Nothing       -> 1
      Just (num, _) -> num + 1
    newSession = currentSession
      { exercises = Map.insert newSessionKey emptyExerciseDraft currentSession.exercises
      }

deleteExercise :: Char -> Int -> Model -> Model
deleteExercise char row model = clearExerciseValidationErrors char row $
  model
    { workingCopy = Map.insert char newSession model.workingCopy
    }
  where
    currentSession = getSession char model
    newSession = Session
      { exercises = Map.delete row currentSession.exercises
      }

step :: Action -> Model -> Transition Model ApplicationEvent
step (SavePlan char) model = savePlan char model
step (ChangePage page) model = withoutEvents
  model { currentView = page }
step (CancelPlan char) model = withoutEvents $
  cancelPlan char model
step (UpdateExerciseName char num newName) model = withoutEvents $
  updateExerciseName newName char num model
step (UpdateExerciseSets char num newSets) model = withoutEvents $
  updateExerciseSets newSets char num model
step (UpdateExerciseReps char num newReps) model = withoutEvents $
  updateExerciseReps newReps char num model
step (UpdateExerciseIntensity char num newIntense) model = withoutEvents $
  updateExerciseIntensity newIntense char num model
step (AddExercise char) model = withoutEvents $ addExercise char model
step (DeleteExercise char row) model = withoutEvents $ deleteExercise char row model
