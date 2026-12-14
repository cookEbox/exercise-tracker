module Main (main) where

import qualified Miso

import Library.Logging (Logger)
import Library.Logging.Console (consoleLogger)
import Model
import Update (update)
import View (view)

app :: Logger -> Miso.App Model Action
app logger =
  Miso.component initialModel (update logger) view

main :: IO ()
main = Miso.startApp Miso.defaultEvents (app consoleLogger)
