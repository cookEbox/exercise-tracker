module Main (main) where

import Data.Maybe (fromMaybe)

import qualified Miso
import Miso.Storage (getLocalStorage)
import Miso.String (unpack)

import Library.Logging (Logger)
import Library.Logging.Console (consoleLogger)
import Library.Enum (enumFromShow)
import General.Preferences (themeStorageKey)
import Model
import Update (update)
import View (view)

app :: Logger -> Model -> Miso.App Model Action
app logger model =
  Miso.component model (update logger) view

onLoad :: IO Model
onLoad = do
  stored <- getLocalStorage themeStorageKey
  let theme = fromMaybe initialModel.preferences.selectedTheme $ stored >>= enumFromShow . unpack
  pure (initialModel
    { preferences = initialModel.preferences
        { selectedTheme = theme
        }
    })

main :: IO ()
main = do
  loadedModel <- onLoad
  Miso.startApp Miso.defaultEvents $ app consoleLogger loadedModel
