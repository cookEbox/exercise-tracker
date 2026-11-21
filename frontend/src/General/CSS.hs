module General.CSS
  ( Theme(..)
  , defaultTheme
  , sheet
  ) where

import Library.CSS
import General.Elements

data Theme = Theme
  { pageBackground :: Color
  , textColour     :: Color
  , accentColour   :: Color
  }

defaultTheme :: Theme
defaultTheme = Theme
  { pageBackground = hex "f6f8f6"
  , textColour     = hex "1d2b20"
  , accentColour   = hex "386641"
  }

sheet :: Theme -> StyleSheet
sheet theme = sheet_
  [ tagRule BODY
      [ fontFamily "system-ui, sans-serif"
      , marginAll 0
      , backgroundColor theme.pageBackground
      , color theme.textColour
      ]

  , classRule AppClass
      [ maxWidth 40
      , marginAuto 3
      , padding 2
      ]

  , classRule CounterClass
      [ display Flex
      , alignItems Centre
      , gap 1.5
      , margin 1.5 0
      ]

  , tagRule BUTTON
      [ fontSize 1
      , paddingXY 0.6 1
      , cursor Pointer
      ]
  ]
