{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Lecture.Task.Logic
  ( LogicM
  , runLogicM
  , listTasks
  , createTask
  , updateTaskState
  , throwDomainError
  , parseTaskId
  )
where

import Control.Monad.Except (MonadError, throwError)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (ReaderT, MonadReader (ask))
import Data.ByteString.Lazy (fromStrict)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (getCurrentTime)
import qualified Data.UUID.V4 as UUID
import Database.SQLite.Simple (Connection)
import Servant (ServerError, err400, errBody, Handler)

import Lecture.Task.Repository (RepoM, runRepoM)
import qualified Lecture.Task.Repository as Repository
import Lecture.Task.Logic.Types

newtype LogicM a = LogicM { runLogicM :: ReaderT Connection Handler a }
  deriving newtype (Applicative, Functor, Monad, MonadError ServerError, MonadIO)

liftRepo :: RepoM a -> LogicM a
liftRepo action = LogicM $ do
  connection <- ask
  liftIO $ runRepoM connection action

listTasks :: LogicM [Task]
listTasks = liftRepo Repository.listTasks

createTask :: Text -> Maybe Text -> LogicM Task
createTask rawTitle rawNotes = do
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
  liftRepo $ Repository.insertTask task

updateTaskState :: Text -> TaskState -> LogicM Task
updateTaskState rawTaskId nextState = do
  case parseTaskId rawTaskId of
    Left err -> throwDomainError err
    Right taskId -> liftRepo (Repository.updateTaskState taskId nextState) >>= \case
      Nothing -> throwDomainError $ InvalidTaskId "Task not found"
      Just task -> pure task

-- Throw a `DomainError` in a monad that has a `MonadError ServerError` instance. (See
-- comment to `RepoM`.)
throwDomainError :: MonadError ServerError m => DomainError -> m a
throwDomainError domainError =
  throwError
    err400
      { errBody = fromStrict $ encodeUtf8 $ errorMessage domainError
      }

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
