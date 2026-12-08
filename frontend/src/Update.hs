module Update (update) where

import qualified Miso

import Library.Logging
import Library.Transition
import Logging.Events (handleEvent)
import Model

update :: Logger -> Action -> Miso.Effect () () Model Action
update logger action = do
  model <- Miso.get
  let transition = step action model
  Miso.put transition.nextModel
  case transition.events of
    [] -> pure ()
    events -> Miso.io_ $ mapM_ (handleEvent logger) events
