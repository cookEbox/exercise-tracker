{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DataKinds        #-}

module General.CSS
  ( Theme(..)
  , lightTheme
  , darkTheme
  , gruvboxLightTheme
  , gruvboxDarkTheme
  , defaultTheme
  , sheet
  ) where

import Library.CSS
import Library.CSS qualified as CSS
import General.Elements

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
  , panelBorder                = hex @0x45574a
  , inputBackground            = hex @0x151e17
  , inputBorder                = hex @0x839687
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

iconButtonStyles :: [Style]
iconButtonStyles =
  [ paddingXY 0.4 0.5
  , width (WidthRem 2.25)
  , fontSize 1.1
  , textAlign TextCentre
  , borderRadius (CSS.rem 0.6)
  ]

sheet :: Theme -> StyleSheet
sheet theme = sheet_
  [ -- Page layout
    tagRule BODY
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

  , classRule TopBannerClass
      [ display Flex
      , alignItems Centre
      , justifyContent JustifyEnd
      , paddingXY 0.75 2
      , backgroundColor theme.panelBackground
      ]

  , classRule PlannerClass
      [ maxWidth 90
      , marginAuto 3
      , padding 2
      ]

  , classRule PlannerToolbarClass
      [ display Flex
      , alignItems Centre
      , justifyContent SpaceBetween
      , margin 1.5 0
      , gap 1
      ]

  , classRule SessionsGridClass
      [ display Grid
      , autoFitColumns 42
      , gap 1.5
      ]

  , classRule ProgrammeActionsClass
      [ margin 1.5 0
      ]

    -- Session layout
  , classRule DaysExerciseClass
      [ borderCollapse Collapse
      , margin 1 0
      ]

    -- Exercise table
  , selectorRule (classTagSelector DaysExerciseClass TH)
      [ textAlign TextLeft
      , paddingXY 0.5 0.25
      , color theme.accentColour
      ]

  , selectorRule (classTagSelector DaysExerciseClass TD)
      [ paddingXY 0.25 0.25
      , verticalAlign VerticalTop
      ]

    -- Input fields
  , selectorRule (classTagSelector DaysExerciseClass INPUT)
      [ paddingXY 0.5 0.8
      , fontSize 1
      , backgroundColor theme.inputBackground
      , color theme.textColour
      , borderWidth (px 1)
      , borderStyle Solid
      , borderColor theme.inputBorder
      , borderRadius (CSS.rem 0.7)
      ]

  , selectorRule (classTagSelector DaysExerciseClass INPUT <: Focus)
      [ borderColor theme.focusColour
      , outline 2 Solid
      , outlineColor theme.focusColour
      ]

    -- Buttons
  , tagRule BUTTON
      [ fontSize 1
      , fontWeight 500
      , paddingXY 0.65 1.4
      , cursor Pointer
      , borderWidth (px 1)
      , borderStyle Solid
      , borderRadius (CSS.rem 0.75)
      , backgroundColor theme.secondaryBackground
      , borderColor theme.secondaryBorder
      , color theme.textColour
      ]

  , classRule ButtonGroupClass
      [ display Flex
      , justifyContent JustifyEnd
      , gap 0.5
      ]

  , classRule PrimaryButtonClass
      [ backgroundColor theme.accentColour
      , borderColor theme.accentColour
      , color theme.accentTextColour
      ]

  , classRule AddExerciseButtonClass
      [ backgroundColor theme.secondaryHoverColour
      , color theme.accentColour
      , borderColor theme.secondaryHoverColour
      , borderRadius (px 999)
      , paddingXY 0.5 1
      , fontSize 0.9
      ]

  , selectorRule
      (classSelector AddExerciseButtonClass <: Enabled <: Hover)
      [ borderColor theme.accentColour
      ]

  , selectorRule (tagSelector BUTTON <: Disabled)
      [ opacity 0.45
      , cursor CursorDefault
      ]

  , selectorRule
      (classSelector PrimaryButtonClass <: Enabled <: Hover)
      [ backgroundColor theme.primaryHoverColour
      ]

  , selectorRule
      (classSelector SecondaryButtonClass <: Enabled <: Hover)
      [ backgroundColor theme.secondaryHoverColour
      ]

  , selectorRule (tagSelector BUTTON <: FocusVisible)
      [ outline 2 Solid
      , outlineColor theme.focusColour
      ]

  , classRule ExerciseActionsClass
      [ width (WidthRem 2.5)
      ]

  , classRule UndoButtonClass
      (iconButtonStyles <> [color theme.accentColour])

  , classRule DeleteButtonClass
      iconButtonStyles

  , selectorRule
      (classSelector UndoButtonClass <: Enabled <: Hover)
      [ backgroundColor theme.secondaryHoverColour
      , borderColor theme.accentColour
      , color theme.accentColour
      ]

  , selectorRule
      (classSelector DeleteButtonClass <: Enabled <: Hover)
      [ backgroundColor theme.destructiveHoverBackground
      , borderColor theme.errorColour
      , color theme.errorColour
      ]

    -- Status indicators
  , classRule SavedStatusClass
      [ color theme.accentColour
      ]

  , classRule UnsavedStatusClass
      [ color theme.unsavedColour
      ]

    -- Session heading
  , classRule SessionPanelClass
      [ backgroundColor theme.panelBackground
      , borderWidth (px 1)
      , borderStyle Solid
      , borderColor theme.panelBorder
      , borderRadius (CSS.rem 1)
      , padding 1.25
      , minWidth (px 0)
      ]

  , classRule SessionTableClass
      [ horizontalScroll
      ]

  , classRule SessionHeaderClass
      [ display Flex
      , alignItems Centre
      , justifyContent SpaceBetween
      , gap 1
      ]

  , classRule SessionHeadingClass
      [ display Flex
      , alignItems Centre
      , gap 1
      ]

  , classRule SessionActionsClass
      [ display Flex
      , alignItems Centre
      , gap 0.25
      ]

  , selectorRule (classTagSelector SessionHeadingClass H2)
      [ fontSize 1.25
      , marginAll 0
      ]

  , selectorRule (classTagSelector SessionHeadingClass P)
      [ marginAll 0
      ]

  , classRule ValidationErrorClass
      [ color theme.errorColour
      , fontSize 0.875
      , margin 0.25 0
      , maxWidth 12
      ]
  ]
