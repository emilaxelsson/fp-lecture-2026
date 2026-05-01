{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Lecture.Task.App
  ( AppM (..)
  , Env
  , TaskRepository (..)
  , mkEnv
  , runAppM
  , throwDomainError
  )
where

import Control.Monad.Except (MonadError, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (MonadIO, MonadReader, ReaderT, asks, runReaderT)
import Data.ByteString.Lazy (fromStrict)
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (UTCTime)
import Data.UUID (UUID)
import Servant (Handler, ServerError, err400, errBody)

import Lecture.Task.Domain
  ( DomainError (..)
  , MonadRepository (..)
  , Task
  , TaskId
  , TaskState
  )

data TaskRepository m = TaskRepository
  { repoListTasks :: m [Task]
  , repoFindTask :: TaskId -> m (Maybe Task)
  , repoInsertTask :: Task -> m Task
  , repoUpdateTaskState :: TaskId -> TaskState -> m (Maybe Task)
  }

data Env = Env
  { envRepository :: TaskRepository IO
  , envClock :: IO UTCTime
  , envUuidSupply :: IO UUID
  }

mkEnv :: TaskRepository IO -> IO UTCTime -> IO UUID -> Env
mkEnv repository currentTimeAction uuidSupplyAction =
  Env
    { envRepository = repository
    , envClock = currentTimeAction
    , envUuidSupply = uuidSupplyAction
    }

newtype AppM a = AppM { unAppM :: ReaderT Env Handler a }
  deriving newtype (Applicative, Functor, Monad, MonadError ServerError, MonadIO, MonadReader Env)

instance MonadRepository AppM where
  repoListTasksM = do
    repository <- asks envRepository
    liftIO $ repoListTasks repository

  repoInsertTaskM task = do
    repository <- asks envRepository
    liftIO $ repoInsertTask repository task

  repoUpdateTaskStateM taskId nextState = do
    repository <- asks envRepository
    liftIO $ repoUpdateTaskState repository taskId nextState

  currentTimeM = asks envClock >>= liftIO

  nextUuidM = asks envUuidSupply >>= liftIO

runAppM :: Env -> AppM a -> Handler a
runAppM env app = runReaderT (unAppM app) env

throwDomainError :: DomainError -> AppM a
throwDomainError domainError =
  throwError
    err400
      { errBody = fromStrict $ encodeUtf8 $ errorMessage domainError
      }
