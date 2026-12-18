{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

{- | Description: Thread utilities. -}
module OM.Fork (
  -- * Actor Communication.
  Actor(..),
  Responder,
  Responded,
  respond,
  call,
  cast,

  -- * Forking Background Processes.
  logUnexpectedTermination,
  ProcessName(..),
  MonadRace(..),
  Race,
  runRace,
  race,
  wait,
) where

import Control.Concurrent
  ( Chan, myThreadId, newEmptyMVar, putMVar, takeMVar, writeChan
  )
import Control.Exception (ErrorCall(ErrorCall))
import Control.Monad (void)
import Control.Monad.Catch (MonadThrow(throwM), MonadCatch, SomeException, try)
import Control.Monad.IO.Class (MonadIO(liftIO))
import Control.Monad.Logger.CallStack
  ( LoggingT(runLoggingT), MonadLoggerIO(askLoggerIO), MonadLogger, logInfo
  , logWarn
  )
import Data.Aeson (ToJSON(toJSON))
import Data.String (IsString)
import Data.Text (Text)
import Data.Void (Void)
import GHC.Conc (atomically)
import OM.Show (showt)
import Prelude
  ( Either(Left, Right), Monad((>>=), return), Semigroup((<>)), Show(show), ($)
  , (.), IO, Monoid
  )
import UnliftIO (MonadUnliftIO)
import qualified Ki.Unlifted as Ki

{- | How to respond to a asynchronous message. -}
newtype Responder a = Responder {
    unResponder :: a -> IO ()
  }
instance ToJSON (Responder a) where
  toJSON _ = toJSON ("<Responder>" :: Text)
instance Show (Responder a) where
  show _ = "Responder"


{- | The class of types that can act as the handle for an asynchronous actor. -}
class Actor a where
  {- | The type of messages associated with the actor. -}
  type Msg a
  {- | The channel through which messages can be sent to the actor. -}
  actorChan :: a -> Msg a -> IO ()
instance Actor (Chan m) where
  type Msg (Chan m) = m
  actorChan = writeChan


{- | Respond to an asynchronous message. -}
respond :: (MonadIO m) => Responder a -> a -> m Responded
respond responder val = do
  liftIO (unResponder responder val)
  return Responded


{- | Send a message to an actor, and wait for a response. -}
call
  :: ( Actor actor
     , MonadIO m
     )
  => actor {- ^ The actor to which we are sending a call request. -}
  -> (Responder a -> Msg actor)
     {- ^
       Given a way for the actor to respond to the message, construct
       a message that should be sent to the actor.

       Typically, your 'Msg' type will look something like this:

       > data MyMsg
       >   = MsgWithResponse SomeData (Responder ResponseType)
       >     -- In this example, this type of message requires a
       >     -- response. We package the responder up as part of the
       >     -- message itself. Idiomatically it is best to put the
       >     -- responder as the last argument so that it is easy to pass
       >     -- 'MsgWithResponse someData' to 'call'.
       >   | MsgWithoutResponse SomeData
       >     -- In this example, this type of message requires no response. It
       >     -- is a "fire and forget" message.

       you will call 'call' like this:

       > do
       >   response <- call actor (MsgWithResponse someData)
       >   -- response :: ResponseType

     -}
  -> m a
call actor mkMessage = liftIO $ do
  mVar <- newEmptyMVar
  actorChan actor (mkMessage (Responder (putMVar mVar)))
  takeMVar mVar


{- | Send a message to an actor, but do not wait for a response. -}
cast :: (Actor actor, MonadIO m) => actor -> Msg actor -> m ()
cast actor = liftIO . actorChan actor


{- |
  Proof that 'respond' was called. Clients can use this type in their
  type signatures when they require that 'respond' be called at least
  once, because calling 'respond' is the only way to generate values of
  this type.
-}
data Responded = Responded


{- | Log (at WARN) when the action terminates for any reason. -}
logUnexpectedTermination :: (MonadLogger m, MonadCatch m)
  => ProcessName
  -> m a
  -> m a
logUnexpectedTermination (ProcessName name) action =
  try action >>= \case
    Left err -> do
      logWarn
        $ "Thread " <> name <> " finished with an error: " <> showt err
      throwM (err :: SomeException)
    Right v -> do
      logWarn $ "Thread " <> name <> " finished normally."
      return v


{- |
  Run a thread race.

  Within the provided action, you can call 'race' to fork new background
  threads. When the action terminates, all background threads forked
  with 'race' are also terminated. Likewise, if any one of the racing
  threads terminates, then all other racing threads are terminated _and_
  'runRace' will throw an exception.

  In any event, when 'runRace' returns, all background threads forked
  by the @action@ using 'race' will have been terminated.
-}
runRace
  :: (MonadRace m)
  => (Race m => m a) {- ^ - @action@: The provided "race" action. -}
  -> m a
runRace action =
  runRaceWithScope action


{- |
  This constraint indicates that we are in the context of a thread race. If any
  threads in the race terminate, then all threads in the race terminate.
  Threads are "in the race" if they were forked using 'race'.
-}
type Race m = (?scope :: Ki.Scope, MonadRace m)


{- |
  A monad that can run and fork threads in a race.

  This class is the implementation hook behind 'runRace', 'race', and 'wait'.
  Its purpose is to keep user code constrained by the race capability instead
  of forcing 'MonadUnliftIO' through the user's call stack.

  Do not call these methods directly. Use 'runRace', 'race', and 'wait'
  instead. The methods are exported only so users can define instances for
  monads that can satisfy the laws below.

  The default instance uses "Ki.Unlifted" for any 'MonadUnliftIO'.
-}
class (Monad m) => MonadRace m where
  -- | Run an action with a fresh race scope.
  --
  -- Laws:
  --
  -- * Every 'forkInRace' call using the provided scope is part of this race.
  -- * Returning from the action waits until all racing threads are terminated.
  -- * If any racing thread terminates first, the whole race terminates and
  --   this method throws.
  -- * The provided scope must not be used outside the dynamic extent of the
  --   action.
  runRaceWithScope :: ((?scope :: Ki.Scope) => m a) -> m a

  -- | Fork an action into an existing race scope.
  --
  -- Laws:
  --
  -- * The action starts concurrently with the caller.
  -- * The forked action is terminated when the race terminates.
  -- * If the forked action terminates, then all other racing threads are
  --   terminated.
  -- * This method returns only after the action has been accepted into the
  --   race.
  -- * The action runs in 'IO', independently from the monad controlling the
  --   race.
  forkInRace :: Ki.Scope -> IO Void -> m ()

  -- | Wait until all threads in the race scope terminate.
  --
  -- Laws:
  --
  -- * This blocks until every thread forked into the scope has terminated.
  -- * This method must not outlive the dynamic extent of 'runRaceWithScope'.
  waitInRace :: Ki.Scope -> m ()


{-# WARNING in "x-om-fork-monad-race-methods" runRaceWithScope
    "MonadRace methods are internal implementation hooks; use runRace instead."
    #-}
{-# WARNING in "x-om-fork-monad-race-methods" forkInRace
    "MonadRace methods are internal implementation hooks; use race instead."
    #-}
{-# WARNING in "x-om-fork-monad-race-methods" waitInRace
    "MonadRace methods are internal implementation hooks; use wait instead."
    #-}


instance {-# OVERLAPPABLE #-} (Monad m, MonadUnliftIO m) => MonadRace m where
  runRaceWithScope action =
    Ki.scoped $ \scope ->
      let ?scope = scope in action
  forkInRace scope action =
    Ki.fork_ scope (liftIO action)
  waitInRace scope =
    liftIO . atomically $ Ki.awaitAll scope


{- |
  Fork a new thread within the context of a race. This thread will be
  terminated when any other racing thread terminates, or else if this
  thread terminates first it will cause all other racing threads to
  be terminated.

  Generally, we normally expect that the thread is a "background thread"
  and will never terminate under "normal" conditions.
-}
race
  :: ( MonadLoggerIO m
     , Race m
     )
  => ProcessName
  -> (forall n.
        ( MonadCatch n
        , MonadIO n
        , MonadLogger n
        )
        => n a
     )
  -> m ()
race name action = do
  logger <- askLoggerIO
  forkInRace ?scope $
    runLoggingT
      ( do
          tid <- liftIO myThreadId
          logUnexpectedTermination name $ do
            logInfo $ "Starting thread (tid, name): " <> showt (tid, name)
            void action
          throwM . ErrorCall $
            "Thread Finished (tid, name): " <> show (tid, name)
      )
      logger


{- | The name of a process. -}
newtype ProcessName = ProcessName
  { unProcessName :: Text
  }
  deriving newtype (IsString, Semigroup, Monoid, Show)


{- | Wait for all racing threads to terminate. -}
wait :: (Race m) => m ()
wait = waitInRace ?scope


