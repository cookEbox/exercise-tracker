module Main (main) where

import Counter (Model (..), Action (..), initialModel, step)
import General.Elements
import qualified Miso as Miso
import Miso.State (modify)
import qualified Miso.CSS as CSS
import Miso.CSS (StyleSheet)
import qualified Miso.Html.Element as H
import qualified Miso.Html.Event as E
import qualified Miso.Html.Property as P

sheet :: StyleSheet
sheet = CSS.sheet_
  [ classRule BodyClass
      [ CSS.fontFamily "system-ui, sans-serif"
      , CSS.margin "0"
      , CSS.backgroundColor (CSS.hex "#f6f8f6")
      , CSS.color (CSS.hex "#1d2b20")
      ]
  , classRule AppClass
      [ CSS.maxWidth "40rem"
      , CSS.margin "3rem auto"
      , CSS.padding "2rem"
      ]
  , classRule CounterClass
      [ CSS.display "flex"
      , CSS.alignItems "center"
      , CSS.gap "1.5rem"
      , CSS.margin "1.5rem 0"
      ]
  , classRule ButtonClass
      [ CSS.fontSize "1rem"
      , CSS.padding "0.6rem 1rem"
      , CSS.cursor "pointer"
      ]
  ]

view :: Model -> Miso.View () () Model Action
view model = H.main_ [P.class_ "app"]
  [ el_ H1 ["Exercise Tracker"]
  , el_ P ["Step 1: a local Haskell app compiled to JavaScript."]
  , elClass_  DIV CounterClass
      [ elAttr_ BUTTON [E.onClick Decrement] ["-"]
      , el_ STRONG [Miso.text (Miso.ms model.count)]
      , elAttr_ BUTTON [E.onClick Increment] ["+"]
      ]
  , elAttr_ BUTTON [E.onClick Reset] ["Reset"]
  ]

update :: Action -> Miso.Effect () () Model Action
update = modify . step

app :: Miso.App Model Action
app = (Miso.component initialModel update view)
  { Miso.styles = [Miso.Sheet sheet]
  }

main :: IO ()
main = Miso.startApp Miso.defaultEvents app

