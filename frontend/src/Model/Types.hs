module Model.Types
  ( Model(..)
  , Action(..)
  , ValidationError(..)
  , Day(..)
  , Page(..)
  , Intensity(..)
  , Progression(..)
  , Exercise(..)
  , ExerciseDraft(..)
  , ExerciseField(..)
  , ExerciseError(..)
  , Session(..)
  , SessionError(..)
  , ApplicationEvent(..)
  , SessionRecord(..)
  , Workout(..)
  , emptyExercise
  , emptyExerciseDraft
  , emptySession
  , initialModel
  , initialSessionDraft
  ) where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Time (UTCTime)

import Library.Logging

data Model = Model
  { currentView      :: Page
  , sessions         :: Map Char (Session Exercise)
  , workingCopy      :: Map Char (Session ExerciseDraft)
  , validationErrors :: Map (Char, Int, ExerciseField) ValidationError
  , today             :: Day
  } deriving (Eq, Show)

data Action
  = ChangePage              Page
  | SavePlan                Char
  | UpdateExerciseName      Char Int String
  | UpdateExerciseSets      Char Int String
  | UpdateExerciseReps      Char Int String
  | UpdateExerciseIntensity Char Int String
  | CancelPlan              Char
  | AddExercise             Char
  | DeleteExercise          Char Int
  deriving (Eq, Show)

data ValidationError
  = InvalidNumber
  | MustBePositive
  | OutOfRange
  deriving (Eq, Show)

newtype Day = Day { day :: Int }
  deriving (Eq, Show)

data Page
  = Page Day
  | Today
  | Planner Char
  deriving (Eq, Show)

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
  , intensity   :: Maybe Float
  , progression :: Maybe Progression
  } deriving (Eq, Show)

data ExerciseDraft = ExerciseDraft
  { nameDraft      :: String
  , setsDraft      :: String
  , repsDraft      :: String
  , intensityDraft :: String
  } deriving (Eq, Show)

data ExerciseField
  = NameField
  | SetsField
  | RepsField
  | IntensityField
  deriving (Eq, Ord, Show)

data ExerciseError = ExerciseError
  { field  :: ExerciseField
  , reason :: ValidationError
  } deriving (Eq, Show)

newtype Session exercise = Session
  { exercises :: Map Int exercise
  } deriving (Eq, Show)

instance Functor Session where
  fmap f (Session exercises) =
    Session (Map.map f exercises)

data SessionError = SessionError
  { sessionId     :: Char
  , rowNumber     :: Int
  , exerciseError :: ExerciseError
  } deriving (Eq, Show)

data ApplicationEvent
  = SessionSaved LogLevel Char
  | SessionSaveRejected LogLevel SessionError
  deriving (Eq, Show)

data SessionRecord = SessionRecord Int UTCTime
  deriving (Eq, Show)

data Workout exercise = Workout SessionRecord (Session exercise)
  deriving (Eq, Show)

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

initialSessionDraft :: Session ExerciseDraft
initialSessionDraft = Session $ Map.fromList
  [ (1, emptyExerciseDraft)
  , (2, emptyExerciseDraft)
  , (3, emptyExerciseDraft)
  ]

initialModel :: Model
initialModel = Model
  { currentView      = Today
  , sessions         = Map.empty
  , workingCopy      = Map.empty
  , validationErrors = Map.empty
  , today            = Day 0
  }
