module General.Elements
  ( module Library.Elements
  , ExerciseClass(..)
  ) where

import Library.Elements

data ExerciseClass
  = AppClass
  | CounterClass
  deriving (Eq, Show)

instance CssClass ExerciseClass where
  className AppClass     = "app"
  className CounterClass = "counter"
