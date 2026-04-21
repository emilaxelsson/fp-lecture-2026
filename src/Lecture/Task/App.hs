{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Lecture.Task.App
  ( AppM (..)
  , Env (..)
  , TaskRepository (..)
  , runAppM
  , throwDomainError
  )
where

import Control.Monad.Except (MonadError, throwError)
import Control.Monad.Reader (MonadIO, MonadReader, ReaderT, runReaderT)
import Data.ByteString.Lazy (fromStrict)
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (UTCTime)
import Data.UUID (UUID)
import Lecture.Task.Domain (DomainError, Task, TaskId, TaskState, domainErrorMessage)
import Servant (Handler, ServerError, err400, errBody)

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

newtype AppM a = AppM { unAppM :: ReaderT Env Handler a }
  deriving newtype (Applicative, Functor, Monad, MonadError ServerError, MonadIO, MonadReader Env)

runAppM :: Env -> AppM a -> Handler a
runAppM env app = runReaderT (unAppM app) env

throwDomainError :: DomainError -> AppM a
throwDomainError domainError =
  throwError
    err400
      { errBody = fromStrict (encodeUtf8 (domainErrorMessage domainError))
      }
