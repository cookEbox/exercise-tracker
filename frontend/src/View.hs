module View (view) where

import qualified Miso

import General.Elements
import Library.View
import Model

data ExerciseRowAttrs model action = ExerciseRowAttrs
  { nameAttrs      :: [InputAttribute model action]
  , setsAttrs      :: [InputAttribute model action]
  , repsAttrs      :: [InputAttribute model action]
  , intensityAttrs :: [InputAttribute model action]
  , deleteAction   :: Maybe action
  , fieldError     :: ExerciseField -> Maybe String
  }

exerciseRow
  :: Int
  -> ExerciseRowAttrs model action
  -> Miso.View context props model action
exerciseRow num rowAttrs =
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
            , ariaLabel ("Exercise " <> Miso.ms num <> " " <> label)
            , size chars
            ]
          inputView = elAttr INPUT (defaultAttrs <> inputAttrs) []
          errors    = validationErrorsShow (rowAttrs.fieldError field)
      in el TD ([inputView] <> errors)
    deleteButton =
      case rowAttrs.deleteAction of
        Nothing -> []
        Just action ->
          [ elClassAttr BUTTON DeleteExerciseButtonClass
              [ onClick action
              , ariaLabel ("Delete exercise " <> Miso.ms num)
              ] ["🗑︎"]
          ]

sessionLayout
  :: [Int]
  -> (Int -> ExerciseRowAttrs model action)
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
    [ exerciseRow num (rowAttrs num)
    | num <- rows
    ]
  ]

viewer :: Day -> Model -> Miso.View () () Model Action
viewer day _ = elClass MAIN AppClass
  [ el H1 ["Exercise Tracker"]
  , el P [txt $ "It is " <> show day.day <> " Yay!"]
  , elAttr BUTTON [onClick $ ChangePage (Planner 'A')] ["Planner"]
  , elClass TABLE DaysExerciseClass (sessionLayout [] emptyExerciseRowAttrs)
  ]
  where
    emptyExerciseRowAttrs
      = const
      . ExerciseRowAttrs [] [] [] [] Nothing
      $ const Nothing

planner :: Char -> Model -> Miso.View () () Model Action
planner char model = elClass MAIN AppClass
  [ el H1 ["Exercise Tracker"]
  , elAttr BUTTON [onClick $ ChangePage Today] ["Today"]
  , elClass DIV SessionPanelClass
      [ elClass DIV SessionHeaderClass
          [ el H2 [txt ("Session " <> [char])]
          , elClass P statusClass
              [ if dirty
                then "○ Unsaved changes"
                else "✓ All changes saved"
              ]
          ]
  , elClass TABLE DaysExerciseClass
    ( sessionLayout (getExerciseRows char model) rowAttrs )
  , elClassAttr BUTTON AddExerciseButtonClass
    [ onClick $ AddExercise char ] ["+ add exercise"]
  , elClass DIV ButtonGroupClass
    [ elClassAttr BUTTON SecondaryButtonClass
        [ onClick  $ CancelPlan char
        , disabled $ not editing
        ] ["Cancel"]

    , elClassAttr BUTTON PrimaryButtonClass
        [ onClick  $ SavePlan char
        , disabled $ not dirty
        ] ["Save"]
      ]
    ]
  ]
  where
    rowAttrs num = ExerciseRowAttrs
      { nameAttrs =
        [ value   $ getExerciseName char num model
        , onInput $ UpdateExerciseName char num
        ]
      , setsAttrs =
        [ value   $ getExerciseSets char num model
        , onInput $ UpdateExerciseSets char num
        ]
      , repsAttrs =
        [ value   $ getExerciseReps char num model
        , onInput $ UpdateExerciseReps char num
        ]
      , intensityAttrs =
        [ value   $ getExerciseIntensity char num model
        , onInput $ UpdateExerciseIntensity char num
        ]
      , deleteAction = Just (DeleteExercise char num)
      , fieldError = \field ->
          validationMessage <$> getValidationError char num field model
      }
    dirty   = hasUnsavedChanges char model
    editing = hasWorkingCopy char model
    statusClass
      | dirty     = UnsavedStatusClass
      | otherwise = SavedStatusClass

validationMessage :: ValidationError -> String
validationMessage InvalidNumber  = "Please enter a valid number."
validationMessage MustBePositive = "Please enter a number greater than zero."
validationMessage OutOfRange     = "The number entered is too large."

view :: Model -> Miso.View () () Model Action
view model = case model.currentView of
  Planner c -> planner c model
  Today     -> viewer model.today model
  Page d    -> viewer d model
