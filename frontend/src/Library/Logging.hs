module Library.Logging
  ( Logger(..)
  , LogLevel(..)
  ) where

data LogLevel
  = Debug
  | Info
  | Warn
  | Error
  deriving (Eq, Ord, Show)

newtype Logger = Logger
  { logMessage :: LogLevel -> String -> IO ()
  }
