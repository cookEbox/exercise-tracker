module Main (main) where

import General.Elements
import General.CSS (sheet, defaultTheme)
import qualified Miso
import Model

data ExerciseRowAttrs model action = ExerciseRowAttrs
  { nameAttrs      :: [InputAttribute model action]
  , setsAttrs      :: [InputAttribute model action]
  , repsAttrs      :: [InputAttribute model action]
  , intensityAttrs :: [InputAttribute model action]
  }

exerciseRow
  :: Int
  -> ExerciseRowAttrs model action
  -> Miso.View context props model action
exerciseRow num rowAttrs = el TR
    [ el TD [elAttr INPUT (attrs "name"      20 ++ rowAttrs.nameAttrs)      [] ]
    , el TD [elAttr INPUT (attrs "sets"      5  ++ rowAttrs.setsAttrs)      [] ]
    , el TD [elAttr INPUT (attrs "reps"      5  ++ rowAttrs.repsAttrs)      [] ]
    , el TD [elAttr INPUT (attrs "intensity" 10 ++ rowAttrs.intensityAttrs) [] ]
    ]
  where
    attrs field chars =
      [ inputType TextInput
      , ariaLabel ("Exercise" <> Miso.ms num <> " " <> field)
      , size chars
      ]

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
    emptyExerciseRowAttrs = const $ ExerciseRowAttrs [] [] [] []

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
      }
    dirty = hasUnsavedChanges char model
    statusClass
      | dirty     = UnsavedStatusClass
      | otherwise = SavedStatusClass

view :: Model -> Miso.View () () Model Action
view model = case model.currentView of
  Planner c -> planner c model
  Today     -> viewer model.today model
  Page d    -> viewer d model

update :: Action -> Miso.Effect () () Model Action
update = Miso.modify . step

app :: Miso.App Model Action
app = (Miso.component initialModel update view)
  { Miso.styles = [Miso.Sheet $ sheet defaultTheme]
  }

main :: IO ()
main = Miso.startApp Miso.defaultEvents app
