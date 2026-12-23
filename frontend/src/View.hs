module View (view) where

import Data.Map qualified as Map

import Miso qualified

import General.Elements
import Library.View
import Library.SVG.Icons (undoSVG, closeSVG, paletteSVG, binSVG)
import Model hiding (planner)
import General.CSS (sheet)
import General.Theme (themeFor, themeLabel)
import Miso.String (ToMisoString)
import Model.Types (ExerciseDraft(..))
import Model.Draft (automaticSetLimit)
import Model.Validation (parseCount)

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
            ] [binSVG]
          ]

sessionLayout
  :: [Miso.View context props model action]
  -> [Miso.View context props model action]
sessionLayout rows =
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
  , el TBODY rows
  ]

viewer :: Model -> Miso.View () () Model Action
viewer model = elClass MAIN AppClass
  [ el H1 ["Exercise Tracker"]
  , elClassAttr BUTTON SecondaryButtonClass
      [onClick $ ChangePage Planner] ["Planner"]
  , display
  ]
  where
    display =
      case getWorkoutDraft model of
        Just workout -> trackerSessionCard workout.draftSession workout.workoutSessionChar
        Nothing      -> el P ["Please create and save a session in the Planner."]

planner :: Model -> Miso.View () () Model Action
planner model = elClass MAIN PlannerClass $
  [ el H1 ["Exercise Planner"]
  , elClass DIV PlannerToolbarClass
    [ elClassAttr BUTTON SecondaryButtonClass
      [onClick $ ChangePage Today] ["Today"]
    , elClassAttr BUTTON SecondaryButtonClass
      [onClick $ Plan AddSession] ["+ Add Session"]
    ]
  , elClass DIV SessionsGridClass sessions
  , elClass DIV ProgrammeActionsClass
    [ elClass DIV ButtonGroupClass
      [ elClassAttr BUTTON SecondaryButtonClass
        [ onClick $ Plan CancelAll
        , disabled $ not editing
        ] ["Cancel All"]
      , elClassAttr BUTTON PrimaryButtonClass
        [ onClick $ Plan SaveAllPlans
        , disabled $ not dirty
        ] ["Save All"]
      ]
    ]
  ]
  where
    sessionIds = getSessionIds model
    sessions =
      [ plannerSessionCard model sessionId label
      | (sessionId, label) <- zip sessionIds ['A' .. 'Z']
      ]
    dirty   = hasProgrammeChanges model
    editing = canRevertProgramme model

data SessionCardConfig = SessionCardConfig
  { header         :: Miso.View () () Model Action
  , updateField    :: ExerciseRowId -> ExerciseField -> String -> Action
  , addExercise    :: Action
  , deleteExercise :: ExerciseRowId -> Action
  , additionalRows :: ExerciseRowId -> ExerciseDraft -> [Miso.View () () Model Action]
  , fieldErrorFor  :: ExerciseRowId -> ExerciseField -> Maybe String
  }

plannerSessionHeader
  :: Model
  -> SessionId
  -> Char
  -> Miso.View () () Model Action
plannerSessionHeader model sessionId label =
  elClass DIV SessionHeaderClass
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
          [ onClick  $ Plan (CancelPlan sessionId)
          , disabled $ not editing
          , ariaLabel ("Revert changes to session " <> Miso.ms [label])
          ] [undoSVG]
      , elClassAttr BUTTON DeleteButtonClass
          [ onClick $ Plan (DeleteSession sessionId)
          , ariaLabel ("Delete session " <> Miso.ms [label])
          ] [closeSVG]
      ]
    ]
  where
    dirty   = hasUnsavedChanges model sessionId
    editing = canRevertSession model sessionId
    statusClass
      | dirty     = UnsavedStatusClass
      | otherwise = SavedStatusClass

plannerSessionConfig
  :: Model
  -> SessionId
  -> Char
  -> SessionCardConfig
plannerSessionConfig model sessionId label = SessionCardConfig
  { header         = plannerSessionHeader model sessionId label
  , updateField    = \row field -> Plan . UpdateExerciseField sessionId row field
  , addExercise    = Plan (AddExercise sessionId)
  , deleteExercise = Plan . DeleteExercise sessionId
  , additionalRows = \_ _ -> []
  -- , additionalRows = \_ _ -> [ el TR [el TD ["Test additional row"]]]
  , fieldErrorFor  = \row field ->
      validationMessage <$> getValidationError sessionId row field model
  }

plannerSessionCard
  :: Model
  -> SessionId
  -> Char
  -> Miso.View () () Model Action
plannerSessionCard model sessionId label =
  case getSession sessionId model of
    Nothing      -> el P ["Session unavailable"]
    Just session -> sessionCard session config
  where
    config = plannerSessionConfig model sessionId label

sessionCard
  :: Session ExerciseDraft
  -> SessionCardConfig
  -> Miso.View () () Model Action
sessionCard session config = elClass DIV SessionPanelClass
  [ config.header
  , elClass DIV SessionTableClass
    [ elClass TABLE DaysExerciseClass (sessionLayout rows)
    ]
  , elClassAttr BUTTON AddExerciseButtonClass
    [onClick config.addExercise] ["+ add exercise"]
  ]
  where
    rows = concat
      [ exerciseRow row (rowAttrs row exercise) : config.additionalRows row exercise
      | (row, exercise) <- Map.toAscList session.exercises
      ]
    rowAttrs
      :: ExerciseRowId
      -> ExerciseDraft
      -> ExerciseRowAttrs Model Action
    rowAttrs row exercise = ExerciseRowAttrs
      { nameAttrs =
        [ value exercise.nameDraft
        , onInput $ config.updateField row NameField
        ]
      , setsAttrs =
        [ value exercise.setsDraft
        , onInput $ config.updateField row SetsField
        ]
      , repsAttrs =
        [ value exercise.repsDraft
        , onInput $ config.updateField row RepsField
        ]
      , intensityAttrs =
        [ value exercise.intensityDraft
        , onInput $ config.updateField row IntensityField
        ]
      , deleteAction = Just (config.deleteExercise row)
      , fieldError   = config.fieldErrorFor row
      }

setInputRow
  :: ExerciseRowId -> Int -> (SetRowId, SetDraft)
  -> Miso.View () () Model Action
setInputRow row number (setId, draft) =
  el TR
    [ el TD
        [ elClass LABEL SetLoadClass
          [ "Load"
          , dropDownFrom
              [(ExternalWeightLoad, "Weight (kg)"), (BodyWeightLoad, "Body ± kg")]
              draft.loadType (Track . ChangeSetLoad row setId)
          ]
        ]
    , elAttr TH [scope RowScope] [txt ("Set " <> show number)]
    , el TD [elAttr INPUT
        [ inputType TextInput
        , size 5
        , ariaLabel (label <> " reps")
        , value draft.setRepsDraft
        , onInput $ Track . UpdateSetReps row setId
        ] []]
    , el TD [elAttr INPUT
        [ inputType TextInput
        , size 10
        , ariaLabel (label <> weightLabel)
        , value draft.weightDraft
        , onInput $ Track . UpdateSetWeight row setId
        ] []]
    , elClass TD ExerciseActionsClass
        [ elClassAttr BUTTON DeleteButtonClass
            [ onClick $ Track (DeleteSet row setId)
            , ariaLabel ("Delete " <> label)
            ] [binSVG]
        ]
    ]
  where
    label = "Exercise " <> Miso.ms (unExerciseRowId row) <> " set " <> Miso.ms number
    weightLabel = case draft.loadType of
      ExternalWeightLoad -> " weight in kilograms"
      BodyWeightLoad     -> " added or assisted weight in kilograms"

trackerSetRows
  :: ExerciseRowId -> ExerciseOutcomeDraft -> [Miso.View () () Model Action]
trackerSetRows row draft =
  zipWith (setInputRow row) [1..] (Map.toAscList draft.setDrafts) <> [addButton]
  where
    addButton = el TR
      [ el TD
        [ elClassAttr BUTTON AddExerciseButtonClass
            [ onClick $ Track (AddSet row)
            , ariaLabel ("Add set to exercise " <> Miso.ms (unExerciseRowId row))
            ] ["+ Add set"]
        ]
      ]

trackerSessionConfig :: Session ExerciseOutcomeDraft -> Char -> SessionCardConfig
trackerSessionConfig session label = SessionCardConfig
  { header         = trackerSessionHeader label
  , updateField    = \row field -> Track . UpdateTrackerExerciseField row field
  , addExercise    = Track AddTrackerExercise
  , deleteExercise = Track . DeleteTrackerExercise
  , additionalRows = \row _ ->
      maybe [] (trackerSetRows row) (Map.lookup row session.exercises)
  , fieldErrorFor  = setWarning
  }
  where
    setWarning :: ExerciseRowId -> ExerciseField -> Maybe String
    setWarning row SetsField = do
      draft <- Map.lookup row session.exercises
      case parseCount draft.exerciseDraft.setsDraft of
        Right (Just count) | not draft.setsEdited && count > automaticSetLimit ->
          Just $ "Only " <> show automaticSetLimit <> " rows created. Use + Add set for more."
        _ -> Nothing
    setWarning _ _ = Nothing

trackerSessionHeader :: Char -> Miso.View () () Model Action
trackerSessionHeader label =
  elClass DIV SessionHeaderClass
    [ elClass DIV SessionHeadingClass
      [ el H2 [txt ("Session " <> [label])]
      ]
    ]

trackerSessionCard
  :: Session ExerciseOutcomeDraft
  -> Char
  -> Miso.View () () Model Action
trackerSessionCard session label =
  sessionCard (exerciseDraft <$> session) (trackerSessionConfig session label)

validationMessage :: ValidationError -> String
validationMessage InvalidNumber  = "Please enter a valid number."
validationMessage MustBePositive = "Please enter a number greater than zero."
validationMessage OutOfRange     = "The number entered is too large."

validationErrorsShow
  :: ToMisoString message
  => Maybe message
  -> [Miso.View context props model action]
validationErrorsShow Nothing = []
validationErrorsShow (Just message) =
  [elClass P ValidationErrorClass [txt message]]

view :: Model -> Miso.View () () Model Action
view model = withStyleSheet (sheet $ themeFor model.preferences.selectedTheme) $
  el DIV
    [ elClass DIV TopBannerClass
      [ paletteSVG
      , autoDropDown themeLabel model.preferences.selectedTheme ChangeTheme
      ]
    , case model.currentView of
        Planner -> planner model
        Today   -> viewer model
        Page _  -> viewer model
    ]
