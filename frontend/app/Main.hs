module Main (main) where

import General.Elements
import General.CSS (sheet, defaultTheme)
import qualified Miso
import Model
import Library.Logging
import Miso.FFI qualified as FFI
import Miso.DSL (jsg, (#))
import Control.Monad (void)

data ExerciseRowAttrs model action = ExerciseRowAttrs
  { nameAttrs      :: [InputAttribute model action]
  , setsAttrs      :: [InputAttribute model action]
  , repsAttrs      :: [InputAttribute model action]
  , intensityAttrs :: [InputAttribute model action]
  , fieldError     :: ExerciseField -> Maybe String
  }

exerciseRow
  :: Int
  -> ExerciseRowAttrs model action
  -> Miso.View context props model action
exerciseRow num rowAttrs = el TR
    [ cell NameField      "name"      20 rowAttrs.nameAttrs
    , cell SetsField      "sets"      5  rowAttrs.setsAttrs
    , cell RepsField      "reps"      5  rowAttrs.repsAttrs
    , cell IntensityField "intensity" 10 rowAttrs.intensityAttrs
    ]
  where
    cell field label chars inputAttrs =
      el TD
        ( elAttr INPUT (attrs label chars <> inputAttrs) []
        : errorViews field
        )

    attrs field chars =
      [ inputType TextInput
      , ariaLabel ("Exercise" <> Miso.ms num <> " " <> field)
      , size chars
      ]
    renderError message = [elClass P ValidationErrorClass [txt message]]
    errorViews field = maybe [] renderError (rowAttrs.fieldError field)

sessionLayout
  :: (Int -> ExerciseRowAttrs model action)
  -> [Miso.View context props model action]
sessionLayout rowAttrs =
  [ el THEAD
    [ el TR
      [ elAttr TH [scope ColumnScope] ["Exercise"]
      , elAttr TH [scope ColumnScope] ["Sets"]
      , elAttr TH [scope ColumnScope] ["Reps"]
      , elAttr TH [scope ColumnScope] ["Intensity"]
      ]
    ]
  , el TBODY
    [ exerciseRow num (rowAttrs num)
    | num <- [1..5]
    ]
  ]

viewer :: Day -> Model -> Miso.View () () Model Action
viewer day _ = elClass MAIN AppClass
  [ el H1 ["Exercise Tracker"]
  , el P [txt $ "It is " <> show day.day <> " Yay!"]
  , elAttr BUTTON [onClick $ ChangePage (Planner 'A')] ["Planner"]
  , elClass TABLE DaysExerciseClass (sessionLayout $ emptyExerciseRowAttrs)
  ]
  where
    emptyExerciseRowAttrs = const . ExerciseRowAttrs [] [] [] [] $ const Nothing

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
  , elClass TABLE DaysExerciseClass (sessionLayout rowAttrs)
  , elClass DIV ButtonGroupClass
    [ elClassAttr BUTTON SecondaryButtonClass
        [ onClick  $ CancelPlan char
        , disabled $ not dirty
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
      , fieldError = \field ->
          validationMessage <$> getValidationError char num field model
      }
    dirty = hasUnsavedChanges char model
    statusClass
      | dirty     = UnsavedStatusClass
      | otherwise = SavedStatusClass

consoleDebug :: Miso.MisoString -> IO ()
consoleDebug message =
  void $ jsg "console" # "debug" $ [message]

consoleInfo :: Miso.MisoString -> IO ()
consoleInfo message =
  void $ jsg "console" # "info" $ [message]

consoleLogger :: Logger
consoleLogger = Logger writeLog
  where
    writeLog level message =
      let output = Miso.ms (show level <> ": " <> message)
      in case level of
        Error -> FFI.consoleError output
        Warn  -> FFI.consoleWarn output
        Debug -> consoleDebug output
        Info  -> consoleInfo output

validationMessage :: ValidationError -> String
validationMessage InvalidNumber  = "Please enter a valid number."
validationMessage MustBePositive = "Please enter a number greater than zero."
validationMessage OutOfRange     = "The number entered is too large."

view :: Model -> Miso.View () () Model Action
view model = case model.currentView of
  Planner c -> planner c model
  Today     -> viewer model.today model
  Page d    -> viewer d model

handleEvent :: Logger -> ApplicationEvent -> IO ()
handleEvent logger (SessionSaved level char) =
  logger.logMessage level ("Session saved: " <> [char])
handleEvent logger (SessionSaveRejected level err) =
  logger.logMessage level ("Session save rejected: " <> show err)

update :: Logger -> Action -> Miso.Effect () () Model Action
update logger action = do
  model <- Miso.get
  let transition = step action model
  Miso.put transition.nextModel
  case transition.events of
    [] -> pure ()
    events -> Miso.io_ $ mapM_ (handleEvent logger) events

app :: Logger -> Miso.App Model Action
app logger = (Miso.component initialModel (update logger) view)
  { Miso.styles = [Miso.Sheet $ sheet defaultTheme]
  }

main :: IO ()
main = Miso.startApp Miso.defaultEvents (app consoleLogger)
