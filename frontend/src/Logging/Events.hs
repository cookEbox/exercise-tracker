module Logging.Events (handleEvent) where

import Library.Logging
import Model

handleEvent :: Logger -> ApplicationEvent -> IO ()
handleEvent logger (SessionSaved level sessionId) =
  logger.logMessage level
    ("Session saved: " <> show (unSessionId sessionId))
handleEvent logger (SessionSaveRejected level err) =
  logger.logMessage level ("Session save rejected: " <> show err)
