module Update (update) where

import qualified Miso
import Miso.Storage (getLocalStorage, setLocalStorage)

import Library.Logging
import Library.Transition
import General.Preferences (themeStorageKey)
import Logging.Events (handleEvent)
import Model

update :: Logger -> Action -> Miso.Effect () () Model Action
update logger action = do
  model <- Miso.get
  let transition = step action model
  Miso.put transition.nextModel

  case action of
    ChangeTheme theme ->
      Miso.sync_ $ do
        setLocalStorage themeStorageKey (Miso.ms $ show theme)
        stored <- getLocalStorage themeStorageKey
        logger.logMessage Debug (show stored)
    _ -> pure ()

  case transition.events of
    [] -> pure ()
    events -> Miso.io_ $ mapM_ (handleEvent logger) events
