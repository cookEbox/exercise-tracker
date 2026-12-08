module Library.Logging.Console (consoleLogger) where

import Control.Monad (void)

import Miso.DSL (jsg, (#))
import Miso.FFI qualified as FFI
import Miso qualified

import Library.Logging

consoleDebug :: Miso.MisoString -> IO ()
consoleDebug message =
  void $ jsg "console" # "debug" $ [message]

consoleInfo :: Miso.MisoString -> IO ()
consoleInfo message =
  void $ jsg "console" # "info" $ [message]

consoleLogger :: Logger
consoleLogger = Logger writeLog
  where
    writeLog level message =
      let output = Miso.ms (show level <> ": " <> message)
      in case level of
        Error -> FFI.consoleError output
        Warn  -> FFI.consoleWarn output
        Debug -> consoleDebug output
        Info  -> consoleInfo output
