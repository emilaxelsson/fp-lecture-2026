module Lecture.Task.Logic (
  LogicM,
  runLogicM,
  listItems,
  listReminders,
  listTasks,
  createTask,
  createReminder,
  updateTaskState,
  agendaView,
  throwDomainError,
) where

import Control.Monad.Except (MonadError, throwError)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader (ask), ReaderT)
import Data.ByteString.Lazy (fromStrict)
import Data.List qualified as List
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock (UTCTime, getCurrentTime, utctDay)
import Data.UUID.V4 qualified as UUID
import Database.SQLite.Simple (Connection)
import Servant (Handler, ServerError, err400, errBody)

import Control.Monad (filterM)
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
  validatedTitle <- either throwDomainError pure (mkItemTitle "Task" rawTitle)
  createdAt <- liftIO getCurrentTime
  newUuid <- liftIO UUID.nextRandom
  let task =
        Task
          { taskId = ItemId newUuid
          , taskTitle = validatedTitle
          , taskNotes = normalizeNotes rawNotes
          , taskState = Todo
          , taskCreatedAt = createdAt
          }
  liftRepo $ Repository.insertTask task

createReminder :: Text -> UTCTime -> LogicM Reminder
createReminder rawTitle reminderDeadline = do
  validatedTitle <- either throwDomainError pure (mkItemTitle "Reminder" rawTitle)
  createdAt <- liftIO getCurrentTime
  newUuid <- liftIO UUID.nextRandom
  liftRepo $
    Repository.insertReminder
      Reminder
        { reminderId = ItemId newUuid
        , reminderTitle = validatedTitle
        , reminderDeadline = reminderDeadline
        , reminderCreatedAt = createdAt
        }

updateTaskState :: ItemId -> TaskState -> LogicM Task
updateTaskState taskId nextState = do
  liftRepo (Repository.updateTaskState taskId nextState) >>= \case
    Nothing -> throwDomainError $ InvalidTaskId "Task not found"
    Just task -> pure task

agendaView :: [Item] -> IO [Item]
agendaView items = do
  reminders <- List.sortOn deadline <$> filterM isDueReminder items
  let tasks = filter isNotDoneTask items
  return $ take 10 $ reminders ++ tasks
 where
  isDueReminder (TaskItem _) = return False
  isDueReminder (ReminderItem (Reminder{reminderDeadline})) = do
    now <- getCurrentTime
    return $ utctDay reminderDeadline == utctDay now

  isNotDoneTask (ReminderItem _) = False
  isNotDoneTask (TaskItem (Task{taskState})) = taskState /= Done

  deadline (TaskItem _) = Nothing
  deadline (ReminderItem (Reminder{reminderDeadline})) = Just reminderDeadline

-- Throw a `DomainError` in a monad that has a `MonadError ServerError` instance. This is
-- a bit like cheating, because `LogicM` should ideally not know about `ServerError`s, but
-- it allows us to use a simple monad stack.
throwDomainError :: (MonadError ServerError m) => DomainError -> m a
throwDomainError domainError =
  throwError
    err400
      { errBody = fromStrict $ encodeUtf8 $ errorMessage domainError
      }

mkItemTitle :: Text -> Text -> Either DomainError ItemTitle
mkItemTitle itemName rawTitle
  | Text.null trimmed = Left $ InvalidTaskTitle $ itemName <> " titles cannot be empty"
  | Text.length trimmed > 120 =
      Left $ InvalidTaskTitle $ itemName <> " titles must be at most 120 characters"
  | otherwise = Right $ ItemTitle trimmed
 where
  trimmed = Text.strip rawTitle

normalizeNotes :: Maybe Text -> Maybe TaskNotes
normalizeNotes rawNotes = do
  strippedNotes <- Text.strip <$> rawNotes
  if Text.null strippedNotes then Nothing else Just (TaskNotes strippedNotes)
