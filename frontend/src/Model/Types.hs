module Model.Types
  ( Model(..)
  , SessionId(..)
  , ExerciseRowId(..)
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
  , ThemeId(..)
  , defaultSessionId
  , emptyExercise
  , emptyExerciseDraft
  , emptySession
  , initialSession
  , initialModel
  , initialSessionDraft
  ) where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Time (UTCTime)

import Library.Logging

newtype SessionId = SessionId
  { unSessionId :: Int
  } deriving (Eq, Ord, Show)

newtype ExerciseRowId = ExerciseRowId
  { unExerciseRowId :: Int
  } deriving (Eq, Ord, Show)

data Model = Model
  { currentView      :: Page
  , sessions         :: Map SessionId (Session Exercise)
  , workingCopy      :: Map SessionId (Session ExerciseDraft)
  , validationErrors :: Map (SessionId, ExerciseRowId, ExerciseField) ValidationError
  , nextSessionId    :: SessionId
  , selectedTheme    :: ThemeId
  , today            :: Day
  } deriving (Eq, Show)

data Action
  = ChangePage              Page
  | ChangeTheme             ThemeId
  | UpdateExerciseName      SessionId ExerciseRowId String
  | UpdateExerciseSets      SessionId ExerciseRowId String
  | UpdateExerciseReps      SessionId ExerciseRowId String
  | UpdateExerciseIntensity SessionId ExerciseRowId String
  | CancelPlan              SessionId
  | AddExercise             SessionId
  | DeleteExercise          SessionId ExerciseRowId
  | DeleteSession           SessionId
  | AddSession
  | SaveAllPlans
  | CancelAll
  deriving (Eq, Show)

data ValidationError
  = InvalidNumber
  | MustBePositive
  | OutOfRange
  deriving (Eq, Show)

data ThemeId
  = Light
  | Dark
  | GruvboxLight
  | GruvboxDark
  deriving (Eq, Show, Enum, Bounded)

newtype Day = Day { day :: Int }
  deriving (Eq, Show)

data Page
  = Page Day
  | Today
  | Planner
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
  , intensity   :: Maybe Double
  , progression :: Maybe Progression
  } deriving (Eq, Show)

data ExerciseDraft = ExerciseDraft
  { nameDraft      :: String
  , setsDraft      :: String
  , repsDraft      :: String
  , intensityDraft :: String
  , progressionDraft :: Maybe Progression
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
  { exercises :: Map ExerciseRowId exercise
  } deriving (Eq, Show)

instance Functor Session where
  fmap f (Session exercises) =
    Session (Map.map f exercises)

data SessionError = SessionError
  { sessionId     :: SessionId
  , rowNumber     :: ExerciseRowId
  , exerciseError :: ExerciseError
  } deriving (Eq, Show)

data ApplicationEvent
  = SessionSaved LogLevel SessionId
  | SessionSaveRejected LogLevel SessionError
  deriving (Eq, Show)

data SessionRecord = SessionRecord Int UTCTime
  deriving (Eq, Show)

data Workout exercise = Workout SessionRecord (Session exercise)
  deriving (Eq, Show)

defaultSessionId :: SessionId
defaultSessionId = SessionId 1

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
  , progressionDraft = Nothing
  }

emptySession :: Session exercise
emptySession = Session Map.empty

initialSessionDraft :: Session ExerciseDraft
initialSessionDraft = Session $ Map.fromList
  [ (ExerciseRowId 1, emptyExerciseDraft)
  , (ExerciseRowId 2, emptyExerciseDraft)
  , (ExerciseRowId 3, emptyExerciseDraft)
  ]

initialSession :: Session Exercise
initialSession = fmap (const emptyExercise) initialSessionDraft

initialModel :: Model
initialModel = Model
  { currentView      = Today
  , sessions         = Map.singleton defaultSessionId initialSession
  , workingCopy      = Map.singleton defaultSessionId initialSessionDraft
  , validationErrors = Map.empty
  , nextSessionId    = SessionId 2
  , selectedTheme    = Light
  , today            = Day 0
  }
