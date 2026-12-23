module Model.Types
  ( Model(..)
  , Programme(..)
  , PlannerState(..)
  , TrackerState(..)
  , Preferences(..)
  , SessionId(..)
  , ExerciseRowId(..)
  , SetRowId(..)
  , Action(..)
  , PlannerAction(..)
  , ValidationError(..)
  , Day(..)
  , Page(..)
  , Intensity(..)
  , Progression(..)
  , Exercise(..)
  , ExerciseDraft(..)
  , LoadType(..)
  , SetDraft(..)
  , ExerciseOutcomeDraft(..)
  , WorkoutDraft(..)
  , ExerciseField(..)
  , ExerciseError(..)
  , Session(..)
  , SessionError(..)
  , ApplicationEvent(..)
  , SessionRecord(..)
  , Workout(..)
  , ThemeId(..)
  , Load(..)
  , SetOutcome(..)
  , ExerciseOutcome(..)
  , SessionOutcome(..)
  , TrackerAction(..)
  , defaultSessionId
  , emptyExercise
  , emptyExerciseDraft
  , emptySession
  , initialSession
  , initialModel
  , emptySetDraft
  , emptyExerciseOutcomeDraft
  , initialProgramme
  , initialPlannerState
  , initialPreferences
  , initialTrackerState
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

newtype SetRowId = SetRowId
  { unSetRowId :: Int
  } deriving (Eq, Ord, Show)

data Model = Model
  { currentView :: Page
  , programme   :: Programme
  , planner     :: PlannerState
  , tracker     :: TrackerState
  , preferences :: Preferences
  , today       :: Day
  } deriving (Eq, Show)

data Programme = Programme
  { sessions        :: Map SessionId (Session Exercise)
  , sessionSequence :: [SessionId]
  , nextSessionId   :: SessionId
  } deriving (Eq, Show)

data PlannerState = PlannerState
  { workingCopy      :: Map SessionId (Session ExerciseDraft)
  , validationErrors :: Map (SessionId, ExerciseRowId, ExerciseField) ValidationError
  } deriving (Eq, Show)

data Preferences = Preferences
  { selectedTheme :: ThemeId
  } deriving (Eq, Show)

data Action
  = ChangePage Page
  | ChangeTheme ThemeId
  | Plan PlannerAction
  | Track TrackerAction
  deriving (Eq, Show)

data TrackerAction 
  = UpdateTrackerExerciseField ExerciseRowId ExerciseField String
  | AddTrackerExercise 
  | DeleteTrackerExercise ExerciseRowId
  | UpdateSetReps ExerciseRowId SetRowId String
  | UpdateSetWeight ExerciseRowId SetRowId String
  | ChangeSetLoad ExerciseRowId SetRowId LoadType
  | AddSet ExerciseRowId
  | DeleteSet ExerciseRowId SetRowId
  deriving (Eq, Show)

data PlannerAction
  = UpdateExerciseField SessionId ExerciseRowId ExerciseField String
  | CancelPlan          SessionId
  | AddExercise         SessionId
  | DeleteExercise      SessionId ExerciseRowId
  | DeleteSession       SessionId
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

data LoadType
  = BodyWeightLoad
  | ExternalWeightLoad
  deriving (Eq, Show)

data SetDraft = SetDraft
  { setRepsDraft :: String
  , weightDraft  :: String
  , loadType     :: LoadType
  } deriving (Eq, Show)

data ExerciseOutcomeDraft = ExerciseOutcomeDraft
  { exerciseDraft :: ExerciseDraft
  , setDrafts     :: Map SetRowId SetDraft
  , setsEdited    :: Bool
  } deriving (Eq, Show)

data WorkoutDraft = WorkoutDraft
  { workoutSessionId   :: SessionId
  , workoutSessionChar :: Char
  , prescribedSession  :: Session Exercise
  , draftSession       :: Session ExerciseOutcomeDraft
  , nextWorkoutRowId   :: ExerciseRowId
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

emptySetDraft :: SetDraft
emptySetDraft = SetDraft
  { setRepsDraft = ""
  , weightDraft  = ""
  , loadType     = ExternalWeightLoad
  }

emptyExerciseOutcomeDraft :: ExerciseOutcomeDraft
emptyExerciseOutcomeDraft = ExerciseOutcomeDraft
  { exerciseDraft = emptyExerciseDraft
  , setDrafts     = Map.empty
  , setsEdited    = False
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

data Load = BodyWeight Double | ExternalWeight Double deriving (Eq, Show)

data SetOutcome = Performed Int Load | Failed Load | NotAttempted deriving (Eq, Show)

data ExerciseOutcome = ExerciseOutcome
  { intended :: Exercise
  , outcome  :: [SetOutcome]
  } deriving (Eq, Show)

data SessionOutcome = SessionOutcome
  { sessionId     :: SessionId
  , sessionChar   :: Char
  , datePerformed :: UTCTime
  , dateRecorded  :: UTCTime
  , prescribed    :: Session Exercise
  , outcome       :: Session ExerciseOutcome
  } deriving (Eq, Show)

data TrackerState = TrackerState
  { currentSession    :: Maybe SessionId
  , sessionHistory    :: [SessionOutcome]
  , workoutInProgress :: Maybe WorkoutDraft
  } deriving (Eq, Show)

initialTrackerState :: TrackerState
initialTrackerState = TrackerState
  { currentSession    = Nothing
  , sessionHistory    = []
  , workoutInProgress = Nothing
  }

initialProgramme :: Programme
initialProgramme = Programme
  { sessions        = Map.singleton defaultSessionId initialSession
  , sessionSequence = []
  , nextSessionId   = SessionId 2
  }

initialPlannerState :: PlannerState
initialPlannerState = PlannerState
  { workingCopy      = Map.singleton defaultSessionId initialSessionDraft
  , validationErrors = Map.empty
  }

initialPreferences :: Preferences
initialPreferences = Preferences
  { selectedTheme = Light
  }

initialModel :: Model
initialModel = Model
  { currentView = Today
  , programme   = initialProgramme
  , planner     = initialPlannerState
  , tracker     = initialTrackerState
  , preferences = initialPreferences
  , today       = Day 0
  }
