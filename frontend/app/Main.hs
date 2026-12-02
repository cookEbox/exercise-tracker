module Main (main) where

import General.Elements
import General.CSS (sheet, defaultTheme)
import qualified Miso
import Model

exerciseRow
  :: Int
  -> [InputAttribute model action]
  -> Miso.View context props model action
exerciseRow num nameAttrs = el TR 
    [ el TD [elAttr INPUT (attrs 20 ++ nameAttrs) [] ] 
    , el TD [elAttr INPUT (attrs 5)  [] ]
    , el TD [elAttr INPUT (attrs 5)  [] ]
    , el TD [elAttr INPUT (attrs 10) [] ]
    ]
  where 
    attrs chars =
      [ inputType TextInput
      , ariaLabel ("Exercise" <> Miso.ms num <> "name")
      , size chars
      ] 

sessionLayout
  :: (Int -> [InputAttribute model action])
  -> [Miso.View context props model action]
sessionLayout nameAttrs =
  [ el THEAD 
    [ el TR 
      [ elAttr TH [scope ColumnScope] ["Exercise"]
      , elAttr TH [scope ColumnScope] ["Sets"]
      , elAttr TH [scope ColumnScope] ["Reps"]
      , elAttr TH [scope ColumnScope] ["Intensity"]
      ]
    ]
  , el TBODY 
    [ exerciseRow 1 (nameAttrs 1) 
    , exerciseRow 2 (nameAttrs 2)
    , exerciseRow 3 (nameAttrs 3)
    , exerciseRow 4 (nameAttrs 4)
    , exerciseRow 5 (nameAttrs 5)
    ]
  ]

viewer :: Day -> Model -> Miso.View () () Model Action
viewer day _ = elClass MAIN AppClass
  [ el H1 ["Exercise Tracker"]
  , el P [txt $ "It is " <> show day.day <> " Yay!"]
  , elAttr BUTTON [onClick $ ChangePage (Planner 'A')] ["Planner"]
  , elClass TABLE DaysExerciseClass (sessionLayout (const []))
  ]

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
  -- , el P [Miso.text "What is in the table"]
  -- , el P [shown $ getSession char model]
  , elClass TABLE DaysExerciseClass (sessionLayout nameAttrs)
  -- , el P [Miso.text "workingCopy"]
  -- , el P [shown model.workingCopy]
  -- , el P [Miso.text "Saved Session"]
  -- , el P [shown model.sessions]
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
    nameAttrs num =
      [ value   $ getExerciseName char num model
      , onInput $ UpdateExerciseName char num
      ]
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

