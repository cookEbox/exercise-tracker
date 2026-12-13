module Library.Transition where

data Transition model events = Transition
  { nextModel :: model
  , events    :: events
  }

withoutEvents :: model -> Transition model [event]
withoutEvents model = Transition model []
