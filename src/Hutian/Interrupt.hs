{-# LANGUAGE ScopedTypeVariables #-}

-- | Cooperative handling of terminal interrupts.
module Hutian.Interrupt
  ( InterruptFlag
  , newInterruptFlag
  , clearInterrupt
  , setInterrupt
  , isInterrupted
  , interruptPending
  , installInterruptHandler
  , raceInterruptWith
  ) where

import Control.Concurrent (forkIOWithUnmask, killThread)
import Control.Concurrent.STM
  ( STM
  , TVar
  , atomically
  , check
  , newEmptyTMVarIO
  , newTVarIO
  , orElse
  , putTMVar
  , readTVar
  , readTVarIO
  , takeTMVar
  , writeTVar
  )
import Control.Exception (finally, mask, onException)
import Control.Monad (void)
import Hutian.Http.Error (trySync)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT)

-- | A flag shared with signal handlers and long-running operations. A 'TVar'
-- lets a blocked request wake up as soon as the flag is set, without polling.
newtype InterruptFlag = InterruptFlag (TVar Bool)

newInterruptFlag :: IO InterruptFlag
newInterruptFlag = InterruptFlag <$> newTVarIO False

clearInterrupt :: InterruptFlag -> IO ()
clearInterrupt (InterruptFlag flag) = atomically (writeTVar flag False)

setInterrupt :: InterruptFlag -> IO ()
setInterrupt (InterruptFlag flag) = atomically (writeTVar flag True)

isInterrupted :: InterruptFlag -> IO Bool
isInterrupted (InterruptFlag flag) = readTVarIO flag

-- | Block until an interrupt is requested. Used with 'STM.orElse' to race a
-- request against the user's interrupt.
interruptPending :: InterruptFlag -> STM ()
interruptPending (InterruptFlag flag) = readTVar flag >>= check

-- | Run an action in a worker thread and stop waiting as soon as the interrupt
-- flag is set. Killing the worker unblocks a read that is waiting on the
-- network, and its bracket closes the connection. 'Nothing' means interrupted;
-- the fallback message is used when the worker exits without a result.
raceInterruptWith :: String -> InterruptFlag -> IO a -> IO (Maybe (Either String a))
raceInterruptWith terminatedUnexpectedly interruptFlag action = mask $ \restore -> do
  outcome <- newEmptyTMVarIO
  finished <- newEmptyTMVarIO
  worker <-
    forkIOWithUnmask $ \unmask ->
      (unmask (trySync action) >>= atomically . putTMVar outcome)
        `finally` atomically (putTMVar finished ())
  let wait =
        atomically $
          (Just <$> takeTMVar outcome)
            `orElse` (interruptPending interruptFlag >> pure Nothing)
            `orElse` (takeTMVar finished >> pure (Just (Left terminatedUnexpectedly)))
  result <- restore wait `onException` killThread worker
  case result of
    Just value -> pure (Just value)
    Nothing -> do
      killThread worker
      atomically (takeTMVar finished)
      pure Nothing

-- | Install a process-wide @SIGINT@ handler. The handler records the
-- interrupt instead of terminating the process, so running commands can stop
-- while hutian keeps running.
installInterruptHandler :: InterruptFlag -> IO ()
installInterruptHandler (InterruptFlag flag) =
  void (installHandler sigINT (Catch (atomically (writeTVar flag True))) Nothing)
