{-# LANGUAGE OverloadedRecordDot #-}
module Counter
  ( Model(..)
  , Action(..)
  , initialModel
  , step
  ) where

-- Domain state and transitions remain completely independent of Miso.
data Model = Model
  { count :: Int
  } deriving (Eq, Show)

data Action = Increment | Decrement | Reset
  deriving (Eq, Show)

initialModel :: Model
initialModel = Model { count = 0 }

step :: Action -> Model -> Model
step Increment model = model { count = model.count + 1 }
step Decrement model = model { count = model.count - 1 }
step Reset _ = initialModel
