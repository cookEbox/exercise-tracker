{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DataKinds        #-}

module General.Theme
  ( Colour
  , Theme(..)
  , lightTheme
  , darkTheme
  , gruvboxLightTheme
  , gruvboxDarkTheme
  , defaultTheme
  , themeFor
  , themeLabel
  ) where

import Library.CSS

import Model.Types (ThemeId(..))

type Colour = Color

data Theme = Theme
  { pageBackground             :: Colour
  , textColour                 :: Colour
  , accentColour               :: Colour
  , focusColour                :: Colour
  , panelBackground            :: Colour
  , panelBorder                :: Colour
  , inputBackground            :: Colour
  , inputBorder                :: Colour
  , secondaryBackground        :: Colour
  , secondaryBorder            :: Colour
  , accentTextColour           :: Colour
  , unsavedColour              :: Colour
  , primaryHoverColour         :: Colour
  , secondaryHoverColour       :: Colour
  , destructiveHoverBackground :: Colour
  , errorColour                :: Colour
  }

lightTheme :: Theme
lightTheme = Theme
  { pageBackground             = hex @0xf6f8f6
  , textColour                 = hex @0x1d2b20
  , accentColour               = hex @0x386641
  , focusColour                = hex @0x386641
  , panelBackground            = hex @0xffffff
  , panelBorder                = hex @0xcdd6ce
  , inputBackground            = hex @0xffffff
  , inputBorder                = hex @0x78867a
  , secondaryBackground        = hex @0xffffff
  , secondaryBorder            = hex @0x78867a
  , accentTextColour           = hex @0xffffff
  , unsavedColour              = hex @0x925b13
  , primaryHoverColour         = hex @0x2b5234
  , secondaryHoverColour       = hex @0xe8efe8
  , destructiveHoverBackground = hex @0xfce8e8
  , errorColour                = hex @0xb91c1c
  }

darkTheme :: Theme
darkTheme = Theme
  { pageBackground             = hex @0x111813
  , textColour                 = hex @0xe8efe8
  , accentColour               = hex @0x88b68c
  , focusColour                = hex @0xa7d6ad
  , panelBackground            = hex @0x202b23
  , panelBorder               = hex @0x45574a
  , inputBackground            = hex @0x151e17
  , inputBorder               = hex @0x839687
  , secondaryBackground        = hex @0x202b23
  , secondaryBorder            = hex @0x839687
  , accentTextColour           = hex @0x142519
  , unsavedColour              = hex @0xe3b76a
  , primaryHoverColour         = hex @0xa2cda6
  , secondaryHoverColour       = hex @0x304336
  , destructiveHoverBackground = hex @0x392525
  , errorColour                = hex @0xef7777
  }

gruvboxLightTheme :: Theme
gruvboxLightTheme = Theme
  { pageBackground             = hex @0xfbf1c7
  , textColour                 = hex @0x3c3836
  , accentColour               = hex @0x626008
  , focusColour                = hex @0x076678
  , panelBackground            = hex @0xebdbb2
  , panelBorder                = hex @0xbdae93
  , inputBackground            = hex @0xf9f5d7
  , inputBorder                = hex @0x7c6f64
  , secondaryBackground        = hex @0xfbf1c7
  , secondaryBorder            = hex @0x7c6f64
  , accentTextColour           = hex @0xfbf1c7
  , unsavedColour              = hex @0x8a550b
  , primaryHoverColour         = hex @0x504d07
  , secondaryHoverColour       = hex @0xf2e5bc
  , destructiveHoverBackground = hex @0xf4d1b8
  , errorColour                = hex @0x9d0006
  }

gruvboxDarkTheme :: Theme
gruvboxDarkTheme = Theme
  { pageBackground             = hex @0x282828
  , textColour                 = hex @0xebdbb2
  , accentColour               = hex @0xb8bb26
  , focusColour                = hex @0x83a598
  , panelBackground            = hex @0x3c3836
  , panelBorder                = hex @0x665c54
  , inputBackground            = hex @0x282828
  , inputBorder                = hex @0xa89984
  , secondaryBackground        = hex @0x3c3836
  , secondaryBorder            = hex @0xa89984
  , accentTextColour           = hex @0x282828
  , unsavedColour              = hex @0xfabd2f
  , primaryHoverColour         = hex @0xd5c54a
  , secondaryHoverColour       = hex @0x48413b
  , destructiveHoverBackground = hex @0x50302c
  , errorColour                = hex @0xff8b7a
  }

defaultTheme :: Theme
defaultTheme = lightTheme

themeFor :: ThemeId -> Theme
themeFor Light        = lightTheme
themeFor Dark         = darkTheme
themeFor GruvboxLight = gruvboxLightTheme
themeFor GruvboxDark  = gruvboxDarkTheme

themeLabel :: ThemeId -> String
themeLabel Light        = "Light"
themeLabel Dark         = "Dark"
themeLabel GruvboxLight = "Gruvbox Light"
themeLabel GruvboxDark  = "Gruvbox Dark"
