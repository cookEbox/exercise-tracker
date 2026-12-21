module Model.Transitions (step) where

import Library.Transition
import Model.Types

import Model.Transitions.Planner (stepPlanner)

step :: Action -> Model -> Transition Model [ApplicationEvent]
step (ChangePage page) model = withoutEvents
  model { currentView = page }
step (ChangeTheme theme) model = withoutEvents
  model
    { preferences = model.preferences
        { selectedTheme = theme
        }
    }
step (Plan action) model = stepPlanner action model
