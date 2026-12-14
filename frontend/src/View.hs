module View (view) where

import Miso qualified

import General.Elements
import Library.View
import Model
import General.CSS (Theme, sheet, lightTheme, darkTheme, gruvboxLightTheme, gruvboxDarkTheme)
import qualified Miso.CSS as CSS
import qualified Miso.Html as Html

data ExerciseRowAttrs model action = ExerciseRowAttrs
  { nameAttrs      :: [InputAttribute model action]
  , setsAttrs      :: [InputAttribute model action]
  , repsAttrs      :: [InputAttribute model action]
  , intensityAttrs :: [InputAttribute model action]
  , deleteAction   :: Maybe action
  , fieldError     :: ExerciseField -> Maybe String
  }

exerciseRow
  :: ExerciseRowId
  -> ExerciseRowAttrs model action
  -> Miso.View context props model action
exerciseRow exerciseRowId rowAttrs =
  el TR
    [ cell NameField      "name"      20 rowAttrs.nameAttrs
    , cell SetsField      "sets"       5 rowAttrs.setsAttrs
    , cell RepsField      "reps"       5 rowAttrs.repsAttrs
    , cell IntensityField "intensity" 10 rowAttrs.intensityAttrs
    , elClass TD ExerciseActionsClass deleteButton
    ]
  where
    cell field label chars inputAttrs =
      let defaultAttrs =
            [ inputType TextInput
            , ariaLabel ("Exercise " <> Miso.ms (unExerciseRowId exerciseRowId) <> " " <> label)
            , size chars
            ]
          inputView = elAttr INPUT (defaultAttrs <> inputAttrs) []
          errors    = validationErrorsShow (rowAttrs.fieldError field)
      in el TD ([inputView] <> errors)
    deleteButton =
      case rowAttrs.deleteAction of
        Nothing -> []
        Just action ->
          [ elClassAttr BUTTON DeleteButtonClass
            [ onClick action
            , ariaLabel ("Delete exercise " <> Miso.ms (unExerciseRowId exerciseRowId))
            ] ["🗑︎"]
          ]

sessionLayout
  :: [ExerciseRowId]
  -> (ExerciseRowId -> ExerciseRowAttrs model action)
  -> [Miso.View context props model action]
sessionLayout rows rowAttrs =
  [ el THEAD
    [ el TR
      [ elAttr TH [scope ColumnScope] ["Exercise"]
      , elAttr TH [scope ColumnScope] ["Sets"]
      , elAttr TH [scope ColumnScope] ["Reps"]
      , elAttr TH [scope ColumnScope] ["Intensity"]
      , elClassAttr TH ExerciseActionsClass
        [ scope ColumnScope
        , ariaLabel "Exercise actions"
        ] []
      ]
    ]
  , el TBODY
    [ exerciseRow exerciseRowId (rowAttrs exerciseRowId)
    | exerciseRowId <- rows
    ]
  ]

viewer :: Day -> Model -> Miso.View () () Model Action
viewer day _ = elClass MAIN AppClass
  [ el H1 ["Exercise Tracker"]
  , el P [txt $ "It is " <> show day.day <> " Yay!"]
  , elClassAttr BUTTON SecondaryButtonClass
      [onClick $ ChangePage (Planner)] ["Planner"]
  , elClass TABLE DaysExerciseClass (sessionLayout [] emptyExerciseRowAttrs)
  ]
  where
    emptyExerciseRowAttrs
      = const
      . ExerciseRowAttrs [] [] [] [] Nothing
      $ const Nothing


planner :: Model -> Miso.View () () Model Action
planner model = elClass MAIN PlannerClass $
  [ el H1 ["Exercise Planner"]
  , elClass DIV PlannerToolbarClass
    [ elClassAttr BUTTON SecondaryButtonClass
      [onClick $ ChangePage Today] ["Today"]
    , elClassAttr BUTTON SecondaryButtonClass
      [onClick AddSession] ["+ Add Session"]
    ]
  , elClass DIV SessionsGridClass sessions
  , elClass DIV ProgrammeActionsClass
    [ elClass DIV ButtonGroupClass
      [ elClassAttr BUTTON SecondaryButtonClass
        [ onClick CancelAll
        , disabled $ not editing
        ] ["Cancel All"]
      , elClassAttr BUTTON PrimaryButtonClass
        [ onClick SaveAllPlans
        , disabled $ not dirty
        ] ["Save All"]
      ]
    ]
  ]
  where
    sessionIds = getSessionIds model
    sessions =
      [ sessionCard model sessionId label
      | (sessionId, label) <- zip sessionIds ['A' .. 'Z']
      ]
    dirty   = hasProgrammeChanges model
    editing = canRevertProgramme model


sessionCard
  :: Model
  -> SessionId
  -> Char
  -> Miso.View () () Model Action
sessionCard model sessionId label = elClass DIV SessionPanelClass
  [ elClass DIV SessionHeaderClass
    [ elClass DIV SessionHeadingClass
      [ el H2 [txt ("Session " <> [label])]
      , elClass P statusClass
        [ if dirty
          then "○ Unsaved changes"
          else "✓ Saved"
        ]
      ]
    , elClass DIV SessionActionsClass
      [ elClassAttr BUTTON UndoButtonClass
          [ onClick  $ CancelPlan sessionId
          , disabled $ not editing
          ] ["⟲"]
      , elClassAttr BUTTON DeleteButtonClass
          [ onClick $ DeleteSession sessionId
          ] ["×"]
      ]
    ]
  , elClass DIV SessionTableClass
    [ elClass TABLE DaysExerciseClass
      ( sessionLayout (getExerciseRows sessionId model) rowAttrs )
    ]
  , elClassAttr BUTTON AddExerciseButtonClass
    [ onClick $ AddExercise sessionId ] ["+ add exercise"]
  ]
  where
    rowAttrs exerciseRowId = ExerciseRowAttrs
      { nameAttrs =
        [ value   $ getExerciseName sessionId exerciseRowId model
        , onInput $ UpdateExerciseName sessionId exerciseRowId
        ]
      , setsAttrs =
        [ value   $ getExerciseSets sessionId exerciseRowId model
        , onInput $ UpdateExerciseSets sessionId exerciseRowId
        ]
      , repsAttrs =
        [ value   $ getExerciseReps sessionId exerciseRowId model
        , onInput $ UpdateExerciseReps sessionId exerciseRowId
        ]
      , intensityAttrs =
        [ value   $ getExerciseIntensity sessionId exerciseRowId model
        , onInput $ UpdateExerciseIntensity sessionId exerciseRowId
        ]
      , deleteAction = Just (DeleteExercise sessionId exerciseRowId)
      , fieldError = \field ->
          validationMessage <$> getValidationError sessionId exerciseRowId field model
        }
    dirty   = hasUnsavedChanges model sessionId
    editing = canRevertSession model sessionId
    statusClass
      | dirty     = UnsavedStatusClass
      | otherwise = SavedStatusClass

validationMessage :: ValidationError -> String
validationMessage InvalidNumber  = "Please enter a valid number."
validationMessage MustBePositive = "Please enter a number greater than zero."
validationMessage OutOfRange     = "The number entered is too large."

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

withStyleSheet
  :: CSS.StyleSheet
  -> Miso.View context props model action
  -> Miso.View context props model action
withStyleSheet stylesheet content =
  el DIV
    [ Html.style_ [] (CSS.renderStyleSheet stylesheet)
    , content
    ]

view :: Model -> Miso.View () () Model Action
view model = withStyleSheet (sheet $ themeFor model.selectedTheme) $
  el DIV
    [ elClass DIV TopBannerClass
      [ autoDropDown themeLabel model.selectedTheme ChangeTheme
      ]
    , case model.currentView of
        Planner -> planner model
        Today   -> viewer model.today model
        Page d  -> viewer d model
    ]
