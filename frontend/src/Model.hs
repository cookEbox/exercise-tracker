module Model
  ( Model(..)
  , Action(..)
  , Page(..)
  , Day(..)
  , initialModel
  , step
  , getSession
  , getExercise
  , getExerciseName
  , getExerciseSets
  , getExerciseReps
  , getExerciseIntensity
  , hasUnsavedChanges
  , unsavedPlans
  ) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Time (UTCTime)
import Text.Read (readMaybe)

-- Application state and navigation types

data Model = Model
  { currentView :: Page
  , sessions    :: Map Char Session
  , workingCopy :: Map Char Session
  , today       :: Day
  } deriving (Eq, Show)

data Action
  = ChangePage              Page
  | SavePlan                Char
  | UpdateExerciseName      Char Int String
  | UpdateExerciseSets      Char Int String
  | UpdateExerciseReps      Char Int String
  | UpdateExerciseIntensity Char Int String
  | CancelPlan              Char
  deriving (Eq, Show)

newtype Day = Day { day :: Int }
  deriving (Eq, Show)

data Page
  = Page Day
  | Today
  | Planner Char
  deriving (Eq, Show)

-- Exercise domain types

data Intensity
  = RPE Int
  | RIR Int
  | Weight Float
  | Reps Int
  deriving (Eq, Show)

data Progression
  = Linear Int
  | Step (Int, Int)
  | Fixed
  | DoubleProgression Intensity
  deriving (Eq, Show)

data Exercise = Exercise
  { name        :: String
  , sets        :: Maybe Int
  , reps        :: Maybe Int
  -- , reps        :: Maybe (Int, Int)
  -- , intensity   :: Maybe Intensity
  , intensity   :: Maybe Int
  , progression :: Maybe Progression
  } deriving (Eq, Show)

newtype Session = Session
  { exercises :: Map Int Exercise
  } deriving (Eq, Show)

-- Workout recording types

data SessionRecord = SessionRecord Int UTCTime
  deriving (Eq, Show)

data Workout = Workout SessionRecord Session
  deriving (Eq, Show)

-- Initial and empty values

emptyExercise :: Exercise
emptyExercise = Exercise
  { name        = ""
  , sets        = Nothing
  , reps        = Nothing
  , intensity   = Nothing
  , progression = Nothing
  }

emptySession :: Session
emptySession = Session Map.empty

initialModel :: Model
initialModel = Model
  { currentView = Today
  , sessions    = Map.empty
  , workingCopy = Map.empty
  , today       = Day 0
  }

-- Normalisation

trimEnd :: String -> String
trimEnd = dropWhileEnd isSpace

normaliseExercise :: Exercise -> Exercise
normaliseExercise exercise = exercise
  { name = trimEnd exercise.name
  }

normaliseSession :: Session -> Session
normaliseSession session = session
  { exercises =
      Map.filter (/= emptyExercise)
        (Map.map normaliseExercise session.exercises)
  }

-- Model queries

getSavedSession :: Char -> Model -> Session
getSavedSession char model =
  Map.findWithDefault emptySession char model.sessions

getSession :: Char -> Model -> Session
getSession char model =
  Map.findWithDefault
    (getSavedSession char model)
    char
    model.workingCopy

getExercise :: Char -> Int -> Model -> Maybe Exercise
getExercise char num model =
  Map.lookup num (getSession char model).exercises

getExerciseField
  :: (a -> String)
  -> (Exercise -> Maybe a)
  -> Char
  -> Int
  -> Model
  -> String
getExerciseField render f char num model =
  maybe "" render $ do
    exercise <- getExercise char num model
    f exercise

getExerciseSets :: Char -> Int -> Model -> String
getExerciseSets = getExerciseField show sets

getExerciseReps :: Char -> Int -> Model -> String
getExerciseReps = getExerciseField show reps

getExerciseIntensity :: Char -> Int -> Model -> String
getExerciseIntensity = getExerciseField show intensity

getExerciseName :: Char -> Int -> Model -> String
getExerciseName = getExerciseField id (Just . name)

-- Unsaved change detection

hasUnsavedChanges :: Char -> Model -> Bool
hasUnsavedChanges char model =
  normaliseSession (getSession char model)
    /= normaliseSession (getSavedSession char model)

unsavedPlans :: Model -> [Char]
unsavedPlans model =
  filter
    (\char -> hasUnsavedChanges char model)
    (Map.keys model.workingCopy)

-- Model updates and plan transitions

updateExercise
  :: (Exercise -> Exercise)
  -> Char
  -> Int
  -> Model
  -> Model
updateExercise f char num model = model
  { workingCopy = Map.insert char updatedSession model.workingCopy
  }
  where
    session         = getSession char model
    exercise        = Map.findWithDefault emptyExercise num session.exercises
    updatedExercise = f exercise
    updatedSession  = session
      { exercises = Map.insert num updatedExercise session.exercises
      }

updateExerciseName :: String -> Char -> Int -> Model -> Model
updateExerciseName newName = updateExercise updateName
  where
    updateName exercise = exercise { name = newName}

updateExerciseSets :: String -> Char -> Int -> Model -> Model
updateExerciseSets newSets = updateExercise updateSets
  where
    updateSets exercise = exercise { sets = readMaybe newSets }

updateExerciseReps :: String -> Char -> Int -> Model -> Model
updateExerciseReps newReps = updateExercise updateReps
  where
    updateReps exercise = exercise { reps = readMaybe newReps }

updateExerciseIntensity :: String -> Char -> Int -> Model -> Model
updateExerciseIntensity newIntense = updateExercise updateIntense
  where
    updateIntense exercise = exercise { intensity = readMaybe newIntense }

savePlan :: Char -> Model -> Model
savePlan char model =
  case Map.lookup char model.workingCopy of
    Nothing      -> model
    Just session -> model
      { sessions    = Map.insert char (normaliseSession session) model.sessions
      , workingCopy = Map.delete char model.workingCopy
      }

cancelPlan :: Char -> Model -> Model
cancelPlan char model = model
  { workingCopy = Map.delete char model.workingCopy
  }

-- Central model transition

step :: Action -> Model -> Model
step (ChangePage page) model = model { currentView = page }
step (SavePlan char) model = savePlan char model
step (CancelPlan char) model = cancelPlan char model
step (UpdateExerciseName char num newName) model =
  updateExerciseName newName char num model
step (UpdateExerciseSets char num newSets) model =
  updateExerciseSets newSets char num model
step (UpdateExerciseReps char num newReps) model =
  updateExerciseReps newReps char num model
step (UpdateExerciseIntensity char num newIntense) model =
  updateExerciseIntensity newIntense char num model
