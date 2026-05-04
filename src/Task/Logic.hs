module Task.Logic (
  LogicM,
  runLogicM,
  listItems,
  createTask,
  createReminder,
  createMeeting,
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
import Task.Logic.Types
import Task.Repository (RepoM, runRepoM)
import Task.Repository qualified as Repository

newtype LogicM a = LogicM {runLogicM :: ReaderT Connection Handler a}
  deriving newtype (Applicative, Functor, Monad, MonadError ServerError, MonadIO)

liftRepo :: RepoM a -> LogicM a
liftRepo action = LogicM $ do
  connection <- ask
  liftIO $ runRepoM connection action

listItems :: LogicM [Item]
listItems = liftRepo Repository.listItems

createTask :: Text -> Maybe Text -> LogicM Task
createTask rawTitle rawNotes = do
  validatedTitle <- either throwDomainError pure (mkItemTitle "Task" rawTitle)
  createdAt <- liftIO getCurrentTime
  newUuid <- liftIO UUID.nextRandom
  let task =
        Task
          { id = ItemId newUuid
          , title = validatedTitle
          , notes = normalizeNotes rawNotes
          , state = Todo
          , createdAt = createdAt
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
        { id = ItemId newUuid
        , title = validatedTitle
        , deadline = reminderDeadline
        , createdAt = createdAt
        }

createMeeting :: Text -> UTCTime -> UTCTime -> LogicM Meeting
createMeeting rawTitle startTime endTime = do
  validatedTitle <- either throwDomainError pure (mkItemTitle "Meeting" rawTitle)
  createdAt <- liftIO getCurrentTime
  newUuid <- liftIO UUID.nextRandom
  liftRepo $
    Repository.insertMeeting
      Meeting
        { id = ItemId newUuid
        , title = validatedTitle
        , startTime = startTime
        , endTime = endTime
        , createdAt = createdAt
        }

updateTaskState :: ItemId -> TaskState -> LogicM Task
updateTaskState taskId nextState = do
  liftRepo (Repository.updateTaskState taskId nextState) >>= \case
    Nothing -> throwDomainError $ InvalidTaskId "Task not found"
    Just task -> pure task

-- | Extract current agenda: items relevant for today, sorted by priority
agendaView :: [Item] -> IO [Item]
agendaView allItems = do
  reminders <- List.sortOn priority <$> filterM scheduledToday allItems
  let tasks = List.sortOn priority $ filter taskNotDone allItems
  return $ reminders ++ take (10 - length reminders) tasks
 where
  scheduledToday (TaskItem _) = return False
  scheduledToday (ReminderItem (Reminder{deadline})) = do
    now <- getCurrentTime
    return $ utctDay deadline == utctDay now
  scheduledToday (MeetingItem (Meeting{startTime})) = do
    now <- getCurrentTime
    return $ utctDay startTime == utctDay now

  taskNotDone (ReminderItem _) = False
  taskNotDone (MeetingItem _) = False
  taskNotDone (TaskItem (Task{state})) = state /= Done

  priority :: Item -> Either Int UTCTime
  priority (TaskItem (Task{state})) = Left $ case state of
    InProgress -> 1
    Todo -> 2
    Done -> 3
  priority (ReminderItem (Reminder{deadline})) = Right deadline
  priority (MeetingItem (Meeting{startTime})) = Right startTime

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
