module Main (main) where

import General.Elements
import General.CSS (sheet, defaultTheme)
import qualified Miso
import Counter (Model (..), Action (..), initialModel, step)
import qualified Miso.Html.Event as E

view :: Model -> Miso.View () () Model Action
view model = elClass MAIN AppClass
  [ el H1 ["Exercise Tracker"]
  , el P ["Step 1: a local Haskell app compiled to JavaScript."]
  , el P ["Step 1a: polish the work flow"]
  , elClass  DIV CounterClass
      [ elAttr BUTTON [E.onClick Decrement] ["-"]
      , el STRONG [Miso.text (Miso.ms model.count)]
      , elAttr BUTTON [E.onClick Increment] ["+"]
      ]
  , elAttr BUTTON [E.onClick Reset] ["Reset"]
  ]

update :: Action -> Miso.Effect () () Model Action
update = Miso.modify . step

app :: Miso.App Model Action
app = (Miso.component initialModel update view)
  { Miso.styles = [Miso.Sheet $ sheet defaultTheme]
  }

main :: IO ()
main = Miso.startApp Miso.defaultEvents app

