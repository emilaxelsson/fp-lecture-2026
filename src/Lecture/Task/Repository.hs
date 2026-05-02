{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Lecture.Task.Repository
  ( RepositoryM (..)
  , runRepositoryM
  , MonadRepository (..)
  , TaskRepository (..)
  )
where

import Control.Monad.Error.Class (MonadError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (MonadIO, MonadReader, ReaderT, ask, runReaderT)
import Servant (Handler, ServerError)

import Lecture.Task.Logic.Types

class MonadIO m => MonadRepository m where
  listTasks :: m [Task]
  insertTask :: Task -> m Task
  updateTaskState :: TaskId -> TaskState -> m (Maybe Task)

data TaskRepository m = TaskRepository
  { listTasksAction :: m [Task]
  , findTaskAction :: TaskId -> m (Maybe Task)
  , insertTaskAction :: Task -> m Task
  , updateTaskStateAction :: TaskId -> TaskState -> m (Maybe Task)
  }

-- The `MonadError ServerError` instance leaks the fact that we're using Servant's
-- `Handler` under the hood. But this allows us to use a simpler monad stack.
newtype RepositoryM a = RepositoryM { unRepositoryM :: ReaderT (TaskRepository IO) Handler a }
  deriving newtype (Applicative, Functor, Monad, MonadError ServerError, MonadIO, MonadReader (TaskRepository IO))

instance MonadRepository RepositoryM where
  listTasks = do
    TaskRepository {listTasksAction} <- ask
    liftIO listTasksAction

  insertTask task = do
    TaskRepository {insertTaskAction} <- ask
    liftIO $ insertTaskAction task

  updateTaskState taskId nextState = do
    TaskRepository {updateTaskStateAction} <- ask
    liftIO $ updateTaskStateAction taskId nextState

runRepositoryM :: TaskRepository IO -> RepositoryM a -> Handler a
runRepositoryM env app = runReaderT (unRepositoryM app) env
