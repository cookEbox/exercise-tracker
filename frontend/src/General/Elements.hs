{-# LANGUAGE InstanceSigs #-}
module General.Elements
  ( module Library.Elements
  , ExerciseClass(..)
  )
  where

import Library.Elements
import Miso.String qualified as Miso

data ExerciseClass
  = AppClass
  | DaysExerciseClass
  | ButtonGroupClass
  | PrimaryButtonClass
  | SecondaryButtonClass
  | SavedStatusClass
  | UnsavedStatusClass
  | SessionPanelClass
  | SessionHeaderClass
  | ValidationErrorClass
  deriving (Eq, Show)

instance CssClass ExerciseClass where
  className :: ExerciseClass -> Miso.MisoString
  className AppClass             = "app"
  className DaysExerciseClass    = "days-exercise-class"
  className ButtonGroupClass     = "button-group"
  className PrimaryButtonClass   = "primary-button"
  className SecondaryButtonClass = "secondary-button"
  className SavedStatusClass     = "saved-status"
  className UnsavedStatusClass   = "unsaved-status"
  className SessionPanelClass    = "session-panel"
  className SessionHeaderClass   = "session-header"
  className ValidationErrorClass = "validation-error"
