module Model.Transitions.Tracker
  ( stepTracker
  ) where

import Data.Map qualified as Map

import Library.Transition (Transition, withoutEvents)
import Model.Types
import Model.Draft
import Model.Queries (getWorkoutDraft)

updateWorkoutDraft
  :: (WorkoutDraft -> WorkoutDraft)
  -> Model
  -> Model
updateWorkoutDraft f model = model
  { tracker = model.tracker
      { workoutInProgress = f <$> getWorkoutDraft model
      }
  }

editSetRows
  :: (Map.Map SetRowId SetDraft -> Map.Map SetRowId SetDraft)
  -> ExerciseOutcomeDraft
  -> ExerciseOutcomeDraft
editSetRows f draft = draft
  { setDrafts = f draft.setDrafts
  , setsEdited = True
  }

addSetRow :: Map.Map SetRowId SetDraft -> Map.Map SetRowId SetDraft
addSetRow rows = Map.insert nextId emptySetDraft rows
  where
    nextId = case Map.lookupMax rows of
      Nothing         -> SetRowId 1
      Just (setId, _) -> SetRowId (unSetRowId setId + 1)

stepTracker :: TrackerAction -> Model -> Transition Model [ApplicationEvent]
stepTracker action model =
  case action of
    UpdateTrackerExerciseField row field input ->
      editRow row (updateWorkoutField field input)
    UpdateSetReps row setId input ->
      editSet row setId $ \s -> s { setRepsDraft = input }
    UpdateSetWeight row setId input ->
      editSet row setId $ \s -> s { weightDraft = input }
    ChangeSetLoad row setId load ->
      editSet row setId $ \s -> s { loadType = load }
    AddSet row ->
      editRow row (editSetRows addSetRow)
    DeleteSet row setId ->
      editRow row (editSetRows (Map.delete setId))
    AddTrackerExercise ->
      edit $ \workout -> workout
        { draftSession = insertExerciseRow
            workout.nextWorkoutRowId
            emptyExerciseOutcomeDraft
            workout.draftSession
        , nextWorkoutRowId = ExerciseRowId
            (unExerciseRowId workout.nextWorkoutRowId + 1)
        }
    DeleteTrackerExercise row ->
      edit $ \workout -> workout
        { draftSession = deleteExerciseDraft row workout.draftSession
        }
  where
    editSet
      :: ExerciseRowId -> SetRowId -> (SetDraft -> SetDraft)
      -> Transition Model [ApplicationEvent]
    editSet row setId f = editRow row (editSetRows (Map.adjust f setId))

    editRow
      :: ExerciseRowId -> (ExerciseOutcomeDraft -> ExerciseOutcomeDraft)
      -> Transition Model [ApplicationEvent]
    editRow row f = edit $ \workout -> workout
      { draftSession = updateExercise f row workout.draftSession }

    edit
      :: (WorkoutDraft -> WorkoutDraft)
      -> Transition Model [ApplicationEvent]
    edit f = withoutEvents (updateWorkoutDraft f model)
