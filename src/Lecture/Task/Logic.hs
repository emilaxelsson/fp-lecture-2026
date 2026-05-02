module Lecture.Task.Logic (
  LogicM,
  runLogicM,
  listItems,
  listReminders,
  listTasks,
  createTask,
  createReminder,
  updateTaskState,
  throwDomainError,
) where

import Control.Monad.Except (MonadError, throwError)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader (ask), ReaderT)
import Data.ByteString.Lazy (fromStrict)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.UUID.V4 qualified as UUID
import Database.SQLite.Simple (Connection)
import Servant (Handler, ServerError, err400, errBody)

import Lecture.Task.Logic.Types
import Lecture.Task.Repository (RepoM, runRepoM)
import Lecture.Task.Repository qualified as Repository

newtype LogicM a = LogicM {runLogicM :: ReaderT Connection Handler a}
  deriving newtype (Applicative, Functor, Monad, MonadError ServerError, MonadIO)

liftRepo :: RepoM a -> LogicM a
liftRepo action = LogicM $ do
  connection <- ask
  liftIO $ runRepoM connection action

listItems :: LogicM [Item]
listItems = liftRepo Repository.listItems

listReminders :: LogicM [Reminder]
listReminders = liftRepo Repository.listReminders

listTasks :: LogicM [Task]
listTasks = liftRepo Repository.listTasks

createTask :: Text -> Maybe Text -> LogicM Task
createTask rawTitle rawNotes = do
  validatedTitle <- either throwDomainError pure (mkTaskTitle rawTitle)
  createdAt <- liftIO getCurrentTime
  newUuid <- liftIO UUID.nextRandom
  let task =
        Task
          { taskId = TaskId newUuid
          , taskTitle = validatedTitle
          , taskNotes = normalizeNotes rawNotes
          , taskState = Todo
          , taskCreatedAt = createdAt
          }
  liftRepo $ Repository.insertTask task

createReminder :: Text -> UTCTime -> LogicM Reminder
createReminder rawTitle reminderDeadline = do
  validatedTitle <- either throwDomainError pure (mkReminderTitle rawTitle)
  createdAt <- liftIO getCurrentTime
  newUuid <- liftIO UUID.nextRandom
  liftRepo $
    Repository.insertReminder
      Reminder
        { reminderId = ReminderId newUuid
        , reminderTitle = validatedTitle
        , reminderDeadline = reminderDeadline
        , reminderCreatedAt = createdAt
        }

updateTaskState :: TaskId -> TaskState -> LogicM Task
updateTaskState taskId nextState = do
  liftRepo (Repository.updateTaskState taskId nextState) >>= \case
    Nothing -> throwDomainError $ InvalidTaskId "Task not found"
    Just task -> pure task

-- Throw a `DomainError` in a monad that has a `MonadError ServerError` instance. (See
-- comment to `RepoM`.)
throwDomainError :: (MonadError ServerError m) => DomainError -> m a
throwDomainError domainError =
  throwError
    err400
      { errBody = fromStrict $ encodeUtf8 $ errorMessage domainError
      }

mkTaskTitle :: Text -> Either DomainError TaskTitle
mkTaskTitle rawTitle
  | Text.null trimmed = Left $ InvalidTaskTitle "Task titles cannot be empty"
  | Text.length trimmed > 120 =
      Left $ InvalidTaskTitle "Task titles must be at most 120 characters"
  | otherwise = Right $ TaskTitle trimmed
 where
  trimmed = Text.strip rawTitle

normalizeNotes :: Maybe Text -> Maybe TaskNotes
normalizeNotes rawNotes = do
  strippedNotes <- Text.strip <$> rawNotes
  if Text.null strippedNotes then Nothing else Just (TaskNotes strippedNotes)

mkReminderTitle :: Text -> Either DomainError ReminderTitle
mkReminderTitle rawTitle
  | Text.null trimmed = Left $ InvalidTaskTitle "Reminder titles cannot be empty"
  | Text.length trimmed > 120 =
      Left $ InvalidTaskTitle "Reminder titles must be at most 120 characters"
  | otherwise = Right $ ReminderTitle trimmed
 where
  trimmed = Text.strip rawTitle
