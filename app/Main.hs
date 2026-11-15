{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Counter (Model (..), Action (..), initialModel, step)
import qualified Miso as Miso
import Miso.Lens (this, (%=))
import qualified Miso.CSS as CSS
import Miso.CSS (StyleSheet)
import qualified Miso.Html.Element as H
import qualified Miso.Html.Event as E
import qualified Miso.Html.Property as P

main :: IO ()
main = Miso.startApp Miso.defaultEvents app

app :: Miso.App Model Action
app = (Miso.component initialModel update view)
  { Miso.styles = [Miso.Sheet sheet]
  }

-- The only Miso-specific state update: use our pure transition function.
update :: Action -> Miso.Effect () () Model Action
update action = this %= step action

view :: Model -> Miso.View () () Model Action
view model = H.main_ [P.class_ "app"]
  [ H.h1_ [] ["Exercise Tracker"]
  , H.p_ [] ["Step 1: a local Haskell app compiled to JavaScript."]
  , H.div_ [P.class_ "counter"]
      [ H.button_ [E.onClick Decrement] ["-"]
      , H.strong_ [] [Miso.text (Miso.ms model.count)]
      , H.button_ [E.onClick Increment] ["+"]
      ]
  , H.button_ [E.onClick Reset] ["Reset"]
  ]

-- CSS authored in Haskell rather than a second frontend language.
sheet :: StyleSheet
sheet = CSS.sheet_
  [ CSS.selector_ "body"
      [ CSS.fontFamily "system-ui, sans-serif"
      , CSS.margin "0"
      , CSS.backgroundColor (CSS.hex "#f6f8f6")
      , CSS.color (CSS.hex "#1d2b20")
      ]
  , CSS.selector_ ".app"
      [ CSS.maxWidth "40rem"
      , CSS.margin "3rem auto"
      , CSS.padding "2rem"
      ]
  , CSS.selector_ ".counter"
      [ CSS.display "flex"
      , CSS.alignItems "center"
      , CSS.gap "1.5rem"
      , CSS.margin "1.5rem 0"
      ]
  , CSS.selector_ "button"
      [ CSS.fontSize "1rem"
      , CSS.padding "0.6rem 1rem"
      , CSS.cursor "pointer"
      ]
  ]
