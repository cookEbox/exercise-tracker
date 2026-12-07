module Logging.Events (handleEvent) where

import Library.Logging
import Model

handleEvent :: Logger -> ApplicationEvent -> IO ()
handleEvent logger (SessionSaved level char) =
  logger.logMessage level ("Session saved: " <> [char])
handleEvent logger (SessionSaveRejected level err) =
  logger.logMessage level ("Session save rejected: " <> show err)
