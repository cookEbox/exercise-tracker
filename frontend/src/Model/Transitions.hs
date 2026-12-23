module Model.Transitions (step) where

import Library.Transition
import Model.Transitions.Planner (stepPlanner)
import Model.Transitions.Tracker
import Model.Types

step :: Action -> Model -> Transition Model [ApplicationEvent]
step (Plan action) model       = stepPlanner action model
step (Track action) model      = stepTracker action model
step (ChangePage page) model   = withoutEvents
  model { currentView = page }
step (ChangeTheme theme) model = withoutEvents
  model
    { preferences = model.preferences
        { selectedTheme = theme
        }
    }
