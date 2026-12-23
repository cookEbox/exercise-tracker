module General.CSS
  ( module General.Theme
  , sheet
  ) where

import Library.CSS
import Library.CSS qualified as CSS
import General.Elements
import General.Theme

iconButtonStyles :: [Style]
iconButtonStyles =
  [ display Flex
  , alignItems Centre
  , justifyContent JustifyCentre
  , padding 0.4
  , width (WidthRem 2.25)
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

  , selectorRule (classTagSelector TopBannerClass SELECT)
      [ fontSize 0.9
      , fontFamily "system-ui, sans-serif"
      , paddingXY 0.4 0.75
      , backgroundColor theme.inputBackground
      , color theme.textColour
      , borderWidth (px 1)
      , borderStyle Solid
      , borderColor theme.inputBorder
      , borderRadius (CSS.rem 0.6)
      , cursor Pointer
      ]

  , selectorRule (classTagSelector TopBannerClass SELECT <: FocusVisible)
      [ outline 2 Solid
      , outlineColor theme.focusColour
      ]

  , classRule PlannerClass
      [ marginAuto 3
      , padding 2
      ]

  , classRule PlannerClass
      [ width FitContent
      , wrappingMaxWidth 44.25 1.5 2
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
      [ display Flex
      , flexWrap "wrap"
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

    -- Actual sets on Today
  , classRule SetLoadClass
      [ display Flex
      , alignItems Centre
      , justifyContent JustifyEnd
      , gap 0.5
      , paddingXY 0.15 0.5
      , color theme.accentColour
      , fontSize 0.875
      ]

  , selectorRule (classTagSelector SetLoadClass SELECT)
      [ fontSize 0.875
      , paddingXY 0.35 0.5
      , backgroundColor theme.inputBackground
      , color theme.textColour
      , borderWidth (px 1)
      , borderStyle Solid
      , borderColor theme.inputBorder
      , borderRadius (CSS.rem 0.6)
      , cursor Pointer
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
      , width (WidthRem 44.25)
      , boxSizing "border-box"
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
