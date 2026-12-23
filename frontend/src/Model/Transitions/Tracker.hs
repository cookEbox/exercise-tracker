module Model.Transitions.Tracker
  ( stepTracker
  ) where

import Library.Transition (Transition, withoutEvents)
import Model.Types
import Model.Draft
import Model.Queries (getTrackerSession)

updateTrackerSession
  :: (Session ExerciseDraft -> Session ExerciseDraft)
  -> Model
  -> Model
updateTrackerSession f model = model
  { tracker = model.tracker
      { workoutInProgress = f <$> getTrackerSession model
      }
  }

stepTracker :: TrackerAction -> Model -> Transition Model [ApplicationEvent]
stepTracker action model =
  case action of
    UpdateTrackerExerciseField row field input ->
      edit $ updateExercise (updateExerciseField field input) row
    AddTrackerExercise ->
      edit addExerciseDraft
    DeleteTrackerExercise row ->
      edit $ deleteExerciseDraft row
  where
    edit
      :: (Session ExerciseDraft -> Session ExerciseDraft)
      -> Transition Model [ApplicationEvent]
    edit f = withoutEvents (updateTrackerSession f model)
