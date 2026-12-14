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

defaultTheme :: Theme
defaultTheme = Theme
  { pageBackground             = hex @0xf6f8f6
  , textColour                 = hex @0x1d2b20
  , accentColour               = hex @0x386641
  , focusColour                = hex @0x386641
  , panelBackground            = hex @0xffffff
  , panelBorder                = hex @0xcdd6ce
  , inputBackground            = hex @0xffffff
  , inputBorder                = hex @0xcdd6ce
  , secondaryBackground        = hex @0xe8efe8
  , secondaryBorder            = hex @0xcdd6ce
  , accentTextColour           = hex @0xffffff
  , unsavedColour              = hex @0x925b13
  , primaryHoverColour         = hex @0x2b5234
  , secondaryHoverColour       = hex @0xe8efe8
  , destructiveHoverBackground = hex @0xffffff
  , errorColour                = hex @0xb91c1c
  }

iconButtonStyles :: Theme -> [Style]
iconButtonStyles theme =
  [ paddingXY 0.4 0.5
  , width (WidthRem 2.25)
  , fontSize 1.1
  , textAlign TextCentre
  , borderRadius (CSS.rem 0.6)
  , backgroundColor theme.inputBackground
  , borderColor theme.inputBorder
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
      , backgroundColor theme.inputBackground
      , borderColor theme.inputBorder
      , color theme.textColour
      ]

  , classRule ButtonGroupClass
      [ display Flex
      , justifyContent JustifyEnd
      , gap 0.5
      , margin 0 0
      ]

  , classRule PrimaryButtonClass
      [ backgroundColor theme.accentColour
      , borderColor theme.accentColour
      , color theme.accentTextColour
      ]

  , classRule SecondaryButtonClass
      [ backgroundColor theme.secondaryBackground
      , borderColor theme.secondaryBorder
      , color theme.textColour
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
      (iconButtonStyles theme <> [color theme.accentColour])

  , classRule DeleteButtonClass
      (iconButtonStyles theme <> [color theme.textColour])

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
