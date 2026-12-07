module Model
  ( Model(..)
  , Action(..)
  , Page(..)
  , Day(..)
  , Transition(..)
  , ApplicationEvent(..)
  , ValidationError(..)
  , ExerciseField(..)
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
  , getValidationError
  ) where

import Data.Char (isSpace)
import Data.Bifunctor (first)
import Data.List (dropWhileEnd)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Time (UTCTime)
import Text.Read (readMaybe)
import Library.Logging

-- Application state and navigation types

data Model = Model
  { currentView      :: Page
  , sessions         :: Map Char (Session Exercise)
  , workingCopy      :: Map Char (Session ExerciseDraft)
  , validationErrors :: Map (Char, Int, ExerciseField) ValidationError
  , today            :: Day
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

data Transition model event = Transition
  { nextModel :: model
  , events    :: [event]
  }

withoutEvents :: model -> Transition model event
withoutEvents model = Transition model []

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
  , validationErrors = Map.empty
  , today       = Day 0
  }

-- Parsing and Validation

parseCount :: String -> Either ValidationError (Maybe Int)
parseCount input
  | all isSpace input = Right Nothing
  | otherwise =
      case readMaybe input of
        Nothing -> Left InvalidNumber
        Just n
          | n <= 0                          -> Left MustBePositive
          | n > toInteger (maxBound :: Int) -> Left OutOfRange
          | otherwise                       -> Right . Just $ fromInteger n

recordValidationError :: SessionError -> Model -> Model
recordValidationError err model = model
  { validationErrors =
      Map.insert key err.exerciseError.reason model.validationErrors
  }
  where
    key =
      ( err.sessionId
      , err.rowNumber
      , err.exerciseError.field
      )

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

parseExerciseDraft :: ExerciseDraft -> Either ExerciseError Exercise
parseExerciseDraft draft = do
  parsedSets <- first (ExerciseError SetsField) $
    parseCount draft.setsDraft
  parsedReps <- first (ExerciseError RepsField) $
    parseCount draft.repsDraft

  pure Exercise
    { name        = draft.nameDraft
    , sets        = parsedSets
    , reps        = parsedReps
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

parseSessionDraft :: Char -> Session ExerciseDraft -> Either SessionError (Session Exercise)
parseSessionDraft char session = Session <$> Map.traverseWithKey parseRow session.exercises
  where
    parseRow num draft =
      first (SessionError char num) (parseExerciseDraft draft)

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
updateExerciseSets newSets char num model =
  refreshValidationError char num SetsField (parseCount newSets) updatedModel
  where
    updatedModel = updateExerciseDraft updateSets char num model
    updateSets exercise = exercise { setsDraft = newSets }

updateExerciseReps :: String -> Char -> Int -> Model -> Model
updateExerciseReps newReps char num model =
  refreshValidationError char num RepsField (parseCount newReps) updatedModel
  where
    updatedModel = updateExerciseDraft updateReps char num model
    updateReps exercise = exercise { repsDraft = newReps }

updateExerciseIntensity :: String -> Char -> Int -> Model -> Model
updateExerciseIntensity newIntense = updateExerciseDraft updateIntense
  where
    updateIntense exercise = exercise { intensityDraft = newIntense }

getValidationError
  :: Char
  -> Int
  -> ExerciseField
  -> Model
  -> Maybe ValidationError
getValidationError char num field model =
  Map.lookup (char, num, field) model.validationErrors

refreshValidationError
  :: Char
  -> Int
  -> ExerciseField
  -> Either ValidationError a
  -> Model
  -> Model
refreshValidationError char num field result model = model
  { validationErrors =
      Map.update refresh key model.validationErrors
  }
  where
    key = (char, num, field)
    refresh _ = case result of
      Left err -> Just err
      Right _  -> Nothing

savePlan :: Char -> Model -> Transition Model ApplicationEvent
savePlan char model =
  maybe (Transition model []) saveDraft $
    Map.lookup char model.workingCopy
  where
    saveDraft draft =
      case parseSessionDraft char draft of
        Left err ->
          Transition
            (recordValidationError err model)
            [SessionSaveRejected Debug err]

        Right session ->
          Transition (commitSession session) [SessionSaved Info char]

    commitSession session = model
      { sessions = Map.insert char
          (normaliseSession session) model.sessions
      , workingCopy = Map.delete char model.workingCopy
      }

cancelPlan :: Char -> Model -> Model
cancelPlan char model = model
  { workingCopy = Map.delete char model.workingCopy
  }

-- Central model transition

step :: Action -> Model -> Transition Model ApplicationEvent
step (SavePlan char) model = savePlan char model
step (ChangePage page) model = withoutEvents
  model { currentView = page }
step (CancelPlan char) model = withoutEvents $
  cancelPlan char model
step (UpdateExerciseName char num newName) model = withoutEvents $
  updateExerciseName newName char num model
step (UpdateExerciseSets char num newSets) model = withoutEvents $
  updateExerciseSets newSets char num model
step (UpdateExerciseReps char num newReps) model = withoutEvents $
  updateExerciseReps newReps char num model
step (UpdateExerciseIntensity char num newIntense) model = withoutEvents $
  updateExerciseIntensity newIntense char num model
