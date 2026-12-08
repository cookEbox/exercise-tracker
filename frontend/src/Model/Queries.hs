module Model.Queries
  ( getSession
  , getExercise
  , getExerciseName
  , getExerciseSets
  , getExerciseReps
  , getExerciseIntensity
  , hasUnsavedChanges
  , unsavedPlans
  ) where

import Data.Map qualified as Map

import Model.Types
import Model.Draft

getSavedSession :: Char -> Model -> Session Exercise
getSavedSession char model =
  Map.findWithDefault emptySession char model.sessions

getSession :: Char -> Model -> Session ExerciseDraft
getSession char model =
  Map.findWithDefault
    (renderExerciseDraft <$> getSavedSession char model)
    char
    model.workingCopy

getExercise :: Char -> Int -> Model -> Maybe ExerciseDraft
getExercise char num model =
  Map.lookup num (getSession char model).exercises

getExerciseField
  :: (ExerciseDraft -> String)
  -> Char
  -> Int
  -> Model
  -> String
getExerciseField f char num model =
  maybe "" f (getExercise char num model)

getExerciseSets :: Char -> Int -> Model -> String
getExerciseSets = getExerciseField setsDraft

getExerciseReps :: Char -> Int -> Model -> String
getExerciseReps = getExerciseField repsDraft

getExerciseIntensity :: Char -> Int -> Model -> String
getExerciseIntensity = getExerciseField intensityDraft

getExerciseName :: Char -> Int -> Model -> String
getExerciseName = getExerciseField nameDraft

hasUnsavedChanges :: Char -> Model -> Bool
hasUnsavedChanges char model =
  normaliseDraftSession (getSession char model)
    /= normaliseDraftSession savedDraft
  where
    savedDraft = renderExerciseDraft <$> getSavedSession char model

unsavedPlans :: Model -> [Char]
unsavedPlans model =
  filter
    (\char -> hasUnsavedChanges char model)
    (Map.keys model.workingCopy)
