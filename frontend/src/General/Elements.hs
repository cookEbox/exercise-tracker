module General.Elements
  ( module Library.Elements
  , ExerciseClass(..)
  )
  where

import Library.Elements

data ExerciseClass
  = AppClass
  | DaysExerciseClass
  | ButtonGroupClass
  | PrimaryButtonClass
  | SecondaryButtonClass
  | AddExerciseButtonClass
  | UndoButtonClass
  | DeleteButtonClass
  | ExerciseActionsClass
  | SavedStatusClass
  | UnsavedStatusClass
  | SessionPanelClass
  | SessionHeaderClass
  | SessionHeadingClass
  | SessionActionsClass
  | ProgrammeActionsClass
  | ValidationErrorClass
  | PlannerClass
  | PlannerToolbarClass
  | SessionsGridClass
  | SessionTableClass
  | TopBannerClass
  deriving (Eq, Show)

instance CssClass ExerciseClass where
  className AppClass               = "app"
  className DaysExerciseClass      = "days-exercise-class"
  className ButtonGroupClass       = "button-group"
  className PrimaryButtonClass     = "primary-button"
  className SecondaryButtonClass   = "secondary-button"
  className AddExerciseButtonClass = "add-exercise-button"
  className UndoButtonClass        = "undo-button"
  className DeleteButtonClass      = "delete-button"
  className ExerciseActionsClass   = "exercise-actions"
  className SavedStatusClass       = "saved-status"
  className UnsavedStatusClass     = "unsaved-status"
  className SessionPanelClass      = "session-panel"
  className SessionHeaderClass     = "session-header"
  className SessionHeadingClass    = "session-heading"
  className SessionActionsClass    = "session-actions"
  className ProgrammeActionsClass  = "programme-actions"
  className ValidationErrorClass   = "validation-error"
  className PlannerClass           = "planner"
  className PlannerToolbarClass    = "planner-toolbar"
  className SessionsGridClass      = "sessions-grid"
  className SessionTableClass      = "session-table"
  className TopBannerClass         = "top-banner"
