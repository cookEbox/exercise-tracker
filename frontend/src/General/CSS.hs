{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DataKinds        #-}

module General.CSS
  ( Theme(..)
  , defaultTheme
  , sheet
  ) where

import Library.CSS
import Library.CSS qualified as CSS
import General.Elements

type Colour = Color

data Theme = Theme
  { pageBackground       :: Colour
  , textColour           :: Colour
  , accentColour         :: Colour
  , inputBackground      :: Colour
  , inputBorder          :: Colour
  , accentTextColour     :: Colour
  , unsavedColour        :: Colour
  , primaryHoverColour   :: Colour
  , secondaryHoverColour :: Colour
  , errorColour          :: Colour
  }

defaultTheme :: Theme
defaultTheme = Theme
  { pageBackground       = hex @0xf6f8f6
  , textColour           = hex @0x1d2b20
  , accentColour         = hex @0x386641
  , inputBackground      = hex @0xffffff
  , inputBorder          = hex @0xcdd6ce
  , accentTextColour     = hex @0xffffff
  , unsavedColour        = hex @0x925b13
  , primaryHoverColour   = hex @0x2b5234
  , secondaryHoverColour = hex @0xe8efe8
  , errorColour          = hex @0xb91c1c
  }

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
      [ borderColor theme.accentColour
      , outline 2 Solid
      , outlineColor theme.accentColour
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
      , backgroundColor theme.inputBackground
      , borderColor theme.inputBorder
      , color theme.textColour
      ]

  , classRule ButtonGroupClass
      [ display Flex
      , justifyContent JustifyEnd
      , gap 0.5
      , margin 1 0
      ]

  , classRule PrimaryButtonClass
      [ backgroundColor theme.accentColour
      , borderColor theme.accentColour
      , color theme.accentTextColour
      ]

  , classRule SecondaryButtonClass
      [ color theme.textColour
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
      , outlineColor theme.accentColour
      ]

  , classRule ExerciseActionsClass
      [ width (WidthRem 2.5)
      ]

  , classRule DeleteExerciseButtonClass
      [ paddingXY 0.4 0.5
      , width (WidthRem 2.25)
      , fontSize 1.1
      , borderRadius (CSS.rem 0.6)
      , backgroundColor theme.inputBackground
      , borderColor theme.inputBorder
      , color theme.textColour
      ]

  , selectorRule
      (classSelector DeleteExerciseButtonClass <: Enabled <: Hover)
      [ color theme.errorColour
      , borderColor theme.errorColour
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
      [ backgroundColor theme.inputBackground
      , borderWidth (px 1)
      , borderStyle Solid
      , borderColor theme.inputBorder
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

  , selectorRule (classTagSelector SessionHeaderClass H2)
      [ fontSize 1.25
      , marginAll 0
      ]

  , selectorRule (classTagSelector SessionHeaderClass P)
      [ marginAll 0
      ]

  , classRule ValidationErrorClass
      [ color theme.errorColour
      , fontSize 0.75
      , margin 0.25 0
      , maxWidth 8
      ]
  ]
