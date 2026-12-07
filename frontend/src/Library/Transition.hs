module Library.Transition where

data Transition model event = Transition
  { nextModel :: model
  , events    :: [event]
  }

withoutEvents :: model -> Transition model event
withoutEvents model = Transition model []
