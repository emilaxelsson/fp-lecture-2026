{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Lecture.Task.Logic
  ( LogicM
  , runLogicM
  , listTasks
  , createTask
  , updateTaskState
  , throwDomainError
  , setTaskState
  , parseTaskId
  )
where

import Control.Monad.Except (MonadError, throwError)
import Control.Monad.IO.Class (MonadIO (..))
import Data.ByteString.Lazy (fromStrict)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import Servant (ServerError, err400, errBody)

import Lecture.Task.Repository (RepositoryM)
import qualified Lecture.Task.Repository as Repository
import Lecture.Task.Logic.Types

newtype LogicM a = LogicM { runLogicM :: RepositoryM a }
  deriving newtype (Applicative, Functor, Monad, MonadError ServerError, MonadIO)

listTasks :: LogicM [Task]
listTasks = LogicM $ Repository.listTasks

createTask :: Text -> Maybe Text -> LogicM Task
createTask rawTitle rawNotes = LogicM $ do
  validatedTitle <- either throwDomainError pure (mkTaskTitle rawTitle)
  createdAt <- liftIO getCurrentTime
  newUuid <- liftIO UUID.nextRandom
  let task = Task
        { taskId = TaskId newUuid
        , taskTitle = validatedTitle
        , taskNotes = normalizeNotes rawNotes
        , taskState = Todo
        , taskCreatedAt = createdAt
        }
  Repository.insertTask task

updateTaskState :: Text -> TaskState -> LogicM Task
updateTaskState rawTaskId nextState = LogicM $ do
  case parseTaskId rawTaskId of
    Left err -> throwDomainError err
    Right taskId -> maybe (throwDomainError $ InvalidTaskId "Task not found") pure =<< Repository.updateTaskState taskId nextState

-- Throw a `DomainError` in a monad that has a `MonadError ServerError` instance. (See
-- comment to `RepositoryM`.)
throwDomainError :: MonadError ServerError m => DomainError -> m a
throwDomainError domainError =
  throwError
    err400
      { errBody = fromStrict $ encodeUtf8 $ errorMessage domainError
      }

setTaskState :: TaskState -> Task -> Task
setTaskState nextState task = task { taskState = nextState }

mkTaskTitle :: Text -> Either DomainError TaskTitle
mkTaskTitle rawTitle
  | Text.null trimmed = Left $ InvalidTaskTitle "Task titles cannot be empty"
  | Text.length trimmed > 120 = Left $ InvalidTaskTitle "Task titles must be at most 120 characters"
  | otherwise = Right $ TaskTitle trimmed
  where
    trimmed = Text.strip rawTitle

normalizeNotes :: Maybe Text -> Maybe TaskNotes
normalizeNotes rawNotes = do
  strippedNotes <- Text.strip <$> rawNotes
  if Text.null strippedNotes then Nothing else Just (TaskNotes strippedNotes)

parseTaskId :: Text -> Either DomainError TaskId
parseTaskId rawTaskId =
  maybe
    (Left (InvalidTaskId "Task ids must be UUIDs"))
    (Right . TaskId)
    (UUID.fromText rawTaskId)
