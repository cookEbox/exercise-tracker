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
  , sessions    :: Map Char (Session Exercise)
  , workingCopy :: Map Char (Session ExerciseDraft)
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
  , intensity   :: Maybe Float
  , progression :: Maybe Progression
  } deriving (Eq, Show)

data ExerciseDraft = ExerciseDraft
  { nameDraft      :: String
  , setsDraft      :: String
  , repsDraft      :: String
  , intensityDraft :: String
  } deriving (Eq, Show)

newtype Session exercise = Session
  { exercises :: Map Int exercise
  } deriving (Eq, Show)

instance Functor Session where
  fmap f (Session exercises) =
    Session (Map.map f exercises)
  
-- Workout recording types

data SessionRecord = SessionRecord Int UTCTime
  deriving (Eq, Show)

data Workout exercise = Workout SessionRecord (Session exercise)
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

emptyExerciseDraft :: ExerciseDraft
emptyExerciseDraft = ExerciseDraft
  { nameDraft      = ""
  , setsDraft      = ""
  , repsDraft      = ""
  , intensityDraft = ""
  }

emptySession :: Session exercise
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

normaliseSession :: Session Exercise -> Session Exercise
normaliseSession session = session
  { exercises =
      Map.filter (/= emptyExercise)
        (Map.map normaliseExercise session.exercises)
  }

normaliseDraftSession
  :: Session ExerciseDraft
  -> Session ExerciseDraft
normaliseDraftSession session = session
  { exercises =
      Map.filter (/= emptyExerciseDraft)
        (Map.map normaliseDraft session.exercises)
  }
  where
    normaliseDraft draft =
      draft { nameDraft = trimEnd draft.nameDraft }

-- Model queries
parseExerciseDraft :: ExerciseDraft -> Exercise
parseExerciseDraft draft = Exercise
  { name        = draft.nameDraft
  , sets        = readMaybe draft.setsDraft
  , reps        = readMaybe draft.repsDraft
  , intensity   = readMaybe draft.intensityDraft
  , progression = Nothing
  }

renderExerciseDraft :: Exercise -> ExerciseDraft
renderExerciseDraft exercise = ExerciseDraft
  { nameDraft      = exercise.name
  , setsDraft      = maybe "" show exercise.sets
  , repsDraft      = maybe "" show exercise.reps
  , intensityDraft = maybe "" show exercise.intensity
  }

parseSessionDraft :: Session ExerciseDraft -> Session Exercise
parseSessionDraft = fmap parseExerciseDraft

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

-- Unsaved change detection

hasUnsavedChanges :: Char -> Model -> Bool
hasUnsavedChanges char model =
  normaliseDraftSession (getSession char model)
    /= normaliseDraftSession savedDraft
  where 
    savedDraft =  renderExerciseDraft <$> getSavedSession char model

unsavedPlans :: Model -> [Char]
unsavedPlans model =
  filter
    (\char -> hasUnsavedChanges char model)
    (Map.keys model.workingCopy)

-- Model updates and plan transitions

updateExerciseDraft
  :: (ExerciseDraft -> ExerciseDraft)
  -> Char
  -> Int
  -> Model
  -> Model
updateExerciseDraft f char num model = model
  { workingCopy = Map.insert char updatedSession model.workingCopy
  }
  where
    session         = getSession char model
    exercise        = Map.findWithDefault emptyExerciseDraft num session.exercises
    updatedExercise = f exercise
    updatedSession  = session
      { exercises = Map.insert num updatedExercise session.exercises
      }

updateExerciseName :: String -> Char -> Int -> Model -> Model
updateExerciseName newName = updateExerciseDraft updateName
  where
    updateName exercise = exercise { nameDraft = newName }

updateExerciseSets :: String -> Char -> Int -> Model -> Model
updateExerciseSets newSets = updateExerciseDraft updateSets
  where
    updateSets exercise = exercise { setsDraft = newSets }

updateExerciseReps :: String -> Char -> Int -> Model -> Model
updateExerciseReps newReps = updateExerciseDraft updateReps
  where
    updateReps exercise = exercise { repsDraft = newReps }

updateExerciseIntensity :: String -> Char -> Int -> Model -> Model
updateExerciseIntensity newIntense = updateExerciseDraft updateIntense
  where
    updateIntense exercise = exercise { intensityDraft = newIntense }

savePlan :: Char -> Model -> Model
savePlan char model =
  case Map.lookup char model.workingCopy of
    Nothing           -> model
    Just sessionDraft -> model
      { sessions    = Map.insert char (newSession sessionDraft) model.sessions
      , workingCopy = Map.delete char model.workingCopy
      }
      where 
        newSession = normaliseSession . parseSessionDraft 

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
