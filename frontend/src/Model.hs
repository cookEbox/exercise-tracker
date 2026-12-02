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
  , hasUnsavedChanges
  , unsavedPlans
  ) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Time (UTCTime)

-- Application state and navigation types

data Model = Model
  { currentView :: Page
  , sessions    :: Map Char Session
  , workingCopy :: Map Char Session
  , today       :: Day
  } deriving (Eq, Show)

data Action
  = ChangePage Page
  | SavePlan Char
  | UpdateExerciseName Char Int String
  | CancelPlan Char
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
  , rep         :: Maybe Int
  , reps        :: Maybe (Int, Int)
  , intensity   :: Maybe Intensity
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
  , rep         = Nothing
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
  { exercises = Map.map normaliseExercise session.exercises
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

getExerciseName :: Char -> Int -> Model -> String
getExerciseName char num model =
  case getExercise char num model of
    Nothing       -> ""
    Just exercise -> exercise.name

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

updateExerciseName :: Char -> Int -> String -> Model -> Model
updateExerciseName char num newName model = model
  { workingCopy = Map.insert char updatedSession model.workingCopy
  }
  where
    session         = getSession char model
    exercise        = Map.findWithDefault emptyExercise num session.exercises
    updatedExercise = exercise { name = newName }
    updatedSession  = session
      { exercises = Map.insert num updatedExercise session.exercises
      }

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
  updateExerciseName char num newName model
