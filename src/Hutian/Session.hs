-- | The interactive session loop. Prompting, interrupt clearing, and input
-- execution are injected effects, so the sequencing can be tested without a
-- terminal, a model, or a job runtime.
module Hutian.Session
  ( Session (..)
  , SessionEffects (..)
  , runSession
  , rememberInput
  ) where

import Control.Monad (unless)
import Hutian.Conversation (Conversation)
import Hutian.Editor (InputMode, PromptBuffers)
import Hutian.History
  ( History
  , inputDestination
  , recordHistory
  )

-- | Everything the loop carries between inputs. Settings and runtime handles
-- stay with the caller and are captured by 'SessionEffects'.
data Session = Session
  { sessionMode :: InputMode
  , sessionBuffers :: PromptBuffers
  , sessionHistory :: History
  , sessionConversation :: Conversation
  }

-- | The terminal and model work one loop iteration performs.
data SessionEffects = SessionEffects
  { -- | Show any notices that arrived while a turn or the prompt was active.
    sessionNotices :: IO ()
  , -- | Read one input, returning the mode and buffers for the next prompt.
    sessionPrompt :: InputMode -> History -> PromptBuffers -> IO (InputMode, Maybe String, PromptBuffers)
  , -- | Clear a previous interrupt before running the input.
    sessionClearInterrupt :: IO ()
  , -- | Run a submitted input and return the updated conversation.
    sessionRunInput :: InputMode -> String -> Conversation -> IO Conversation
  , -- | Record the conversation after every completed turn. This is the exact
    -- state a later session needs, including aborted tool results.
    sessionSnapshot :: Conversation -> IO ()
  }

-- | Prompt until input ends. Each submitted input is remembered, clears the
-- interrupt, runs, and leaves its conversation for the next turn. The
-- conversation is snapshotted after each turn so a crash still leaves the last
-- completed state; an empty session gets one snapshot on exit.
runSession :: SessionEffects -> Session -> IO ()
runSession effects = loop False
  where
    loop snapshotted session = do
      sessionNotices effects
      (nextMode, input, nextBuffers) <-
        sessionPrompt effects
          (sessionMode session)
          (sessionHistory session)
          (sessionBuffers session)
      -- A job may have finished while the prompt was open, so show those
      -- notices before the next turn starts.
      sessionNotices effects
      let prompted =
            session
              { sessionMode = nextMode
              , sessionBuffers = nextBuffers
              }
      case input of
        Nothing ->
          unless snapshotted $
            sessionSnapshot effects (sessionConversation session)
        Just text -> do
          let history' = rememberInput nextMode text (sessionHistory session)
          sessionClearInterrupt effects
          conversation <-
            sessionRunInput effects nextMode text (sessionConversation session)
          sessionSnapshot effects conversation
          loop
            True
            prompted
              { sessionHistory = history'
              , sessionConversation = conversation
              }

-- | Record a non-blank input in the history for its mode.
rememberInput :: InputMode -> String -> History -> History
rememberInput mode text history =
  case inputDestination mode text of
    Nothing -> history
    Just target -> recordHistory target text history
