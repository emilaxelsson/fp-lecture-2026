module Lecture.Task.Repository (
  RepoM,
  runRepoM,
  TaskState (..),
  initializeDatabase,
  listItems,
  listReminders,
  listTasks,
  findTask,
  insertReminder,
  insertTask,
  updateTaskState,
) where

import Control.Exception (throwIO)
import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader, ReaderT, ask, runReaderT)
import Data.Aeson (
  FromJSON (parseJSON),
  ToJSON,
  Value (Object),
  eitherDecodeStrict',
  encode,
  withObject,
  (.!=),
  (.:),
  (.:?),
 )
import Data.Text (Text)
import Data.Text.Encoding qualified as Text
import Data.Text.Lazy qualified as LazyText
import Data.Text.Lazy.Encoding qualified as LazyText
import Data.Time.Clock (UTCTime)
import Data.UUID qualified as UUID
import Database.SQLite.Simple (
  Connection,
  FromRow (fromRow),
  Only (Only),
  execute,
  execute_,
  field,
  query,
  query_,
 )
import GHC.Generics (Generic)

import JsonUtils (PrefixedConstructorsKebab (..), PrefixedFields (..))
import Lecture.Task.Logic.Types (Item (..), Reminder (..), ReminderId (..), Task (..), TaskId)
import Lecture.Task.Logic.Types qualified as Logic
import Utils (asText)

{-

# List tasks
sqlite3 -json tasks.db "SELECT id, doc FROM tasks"

# List reminders
sqlite3 -json tasks.db "SELECT id, doc FROM reminders"

-}

newtype RepoM a = RepoM {unRepoM :: ReaderT Connection IO a}
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader Connection)

runRepoM :: Connection -> RepoM a -> IO a
runRepoM connection action = runReaderT (unRepoM action) connection

data TaskState
  = Todo
  | InProgress
  | Done
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedConstructorsKebab "" TaskState)

data StoredTaskDocument = StoredTaskDocument
  { storedDocumentVersion :: Int
  , storedDocumentTitle :: Text
  , storedDocumentNotes :: Maybe Text
  , storedDocumentState :: TaskState
  , storedDocumentCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON) via (PrefixedFields "storedDocument" StoredTaskDocument)

data StoredTaskDocumentV1 = StoredTaskDocumentV1
  { storedLegacyTitle :: Text
  , storedLegacyNotes :: Maybe Text
  , storedLegacyIsCompleted :: Bool
  , storedLegacyCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON) via (PrefixedFields "storedLegacy" StoredTaskDocumentV1)

data StoredReminderDocument = StoredReminderDocument
  { storedReminderVersion :: Int
  , storedReminderTitle :: Text
  , storedReminderDeadline :: UTCTime
  , storedReminderCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (ToJSON) via (PrefixedFields "storedReminder" StoredReminderDocument)

data TaskRow = TaskRow
  { rowId :: Text
  , rowDocument :: Text
  }

data ReminderRow = ReminderRow
  { rowReminderId :: Text
  , rowReminderDocument :: Text
  }

data TableInfoRow = TableInfoRow
  { tableColumnName :: Text
  }

instance FromRow TaskRow where
  fromRow = TaskRow <$> field <*> field

instance FromRow ReminderRow where
  fromRow = ReminderRow <$> field <*> field

instance FromRow TableInfoRow where
  fromRow = do
    _cid <- field @Int
    columnName <- field
    _columnType <- field @Text
    _notNull <- field @Int
    _defaultValue <- field @(Maybe Text)
    _isPrimaryKey <- field @Int
    pure $ TableInfoRow columnName

instance FromJSON StoredTaskDocument where
  parseJSON = withObject "StoredTaskDocument" $ \objectValue -> do
    maybeVersion <- objectValue .:? "version"
    case maybeVersion :: Maybe Int of
      Nothing -> fromLegacy <$> parseLegacy objectValue
      Just 1 -> fromLegacy <$> parseLegacy objectValue
      Just 2 -> do
        PrefixedFields document <-
          parseJSON @(PrefixedFields "storedDocument" StoredTaskDocument) (Object objectValue)
        pure document
      Just version -> fail ("Unsupported stored task version: " <> show version)
   where
    parseLegacy objectValue = do
      PrefixedFields legacyDocument <-
        parseJSON @(PrefixedFields "storedLegacy" StoredTaskDocumentV1) (Object objectValue)
      pure legacyDocument

instance FromJSON StoredReminderDocument where
  parseJSON = withObject "StoredReminderDocument" $ \objectValue -> do
    version <- objectValue .:? "version" .!= 1
    deadline <- objectValue .: "deadline"
    title <- objectValue .:? "title" .!= "Reminder"
    createdAt <- objectValue .:? "createdAt" .!= deadline
    case version :: Int of
      1 ->
        pure
          StoredReminderDocument
            { storedReminderVersion = 2
            , storedReminderTitle = title
            , storedReminderDeadline = deadline
            , storedReminderCreatedAt = createdAt
            }
      2 ->
        pure
          StoredReminderDocument
            { storedReminderVersion = 2
            , storedReminderTitle = title
            , storedReminderDeadline = deadline
            , storedReminderCreatedAt = createdAt
            }
      unsupportedVersion -> fail ("Unsupported stored reminder version: " <> show unsupportedVersion)

initializeDatabase :: RepoM ()
initializeDatabase = do
  connection <- RepoM ask
  liftIO $ do
    execute_
      connection
      "CREATE TABLE IF NOT EXISTS tasks (id TEXT PRIMARY KEY, doc TEXT NOT NULL)"
    execute_
      connection
      "CREATE TABLE IF NOT EXISTS reminders (id TEXT PRIMARY KEY, doc TEXT NOT NULL)"

    reminderColumns <- query_ connection "PRAGMA table_info(reminders)"
    when (any ((== "task_id") . tableColumnName) reminderColumns) $
      migrateLegacyRemindersTable connection

listItems :: RepoM [Item]
listItems = do
  tasks <- listTasks
  reminders <- listReminders
  pure $ (TaskItem <$> tasks) <> (ReminderItem <$> reminders)

listTasks :: RepoM [Task]
listTasks = do
  connection <- RepoM ask
  rows <- liftIO $ query_ connection "SELECT id, doc FROM tasks ORDER BY id"
  liftIO $ mapM hydrateTaskRow rows

listReminders :: RepoM [Reminder]
listReminders = do
  connection <- RepoM ask
  rows <- liftIO $ query_ connection "SELECT id, doc FROM reminders ORDER BY id"
  liftIO $ mapM hydrateReminderRow rows

findTask :: TaskId -> RepoM (Maybe Task)
findTask persistedTaskId = do
  connection <- RepoM ask
  rows <-
    liftIO $
      query connection "SELECT id, doc FROM tasks WHERE id = ?" (Only (asText persistedTaskId))
  case rows of
    [] -> pure Nothing
    row : _ -> liftIO $ Just <$> hydrateTaskRow row

insertTask :: Task -> RepoM Task
insertTask task@Task{taskId = persistedTaskId} = do
  connection <- RepoM ask
  liftIO $ do
    execute
      connection
      "INSERT INTO tasks (id, doc) VALUES (?, ?)"
      (asText persistedTaskId, encodeStoredTaskDocumentText (toStoredTaskDocument task))
    pure task

insertReminder :: Reminder -> RepoM Reminder
insertReminder reminder@Reminder{reminderId = persistedReminderId} = do
  connection <- RepoM ask
  liftIO $ do
    execute
      connection
      "INSERT INTO reminders (id, doc) VALUES (?, ?)"
      ( asText persistedReminderId
      , encodeStoredReminderDocumentText (toStoredReminderDocument reminder)
      )
    pure reminder

updateTaskState :: TaskId -> Logic.TaskState -> RepoM (Maybe Task)
updateTaskState persistedTaskId nextState = do
  connection <- ask
  rows <-
    liftIO $
      query connection "SELECT id, doc FROM tasks WHERE id = ?" (Only (asText persistedTaskId))
  case rows of
    [] -> pure Nothing
    row : _ -> liftIO $ do
      document <- decodeTaskRowDocument row
      let updatedDocument = document{storedDocumentState = toStoredTaskState nextState}
      execute
        connection
        "UPDATE tasks SET doc = ? WHERE id = ?"
        ( encodeStoredTaskDocumentText updatedDocument
        , asText persistedTaskId
        )
      pure $ Just $ fromStoredTaskDocument persistedTaskId updatedDocument

------------------------------------------------------------------------------------------
-- Local conversions
------------------------------------------------------------------------------------------

toStoredTaskDocument :: Task -> StoredTaskDocument
toStoredTaskDocument Task{taskTitle, taskNotes, taskState, taskCreatedAt} =
  StoredTaskDocument
    { storedDocumentVersion = 2
    , storedDocumentTitle = asText taskTitle
    , storedDocumentNotes = asText <$> taskNotes
    , storedDocumentState = toStoredTaskState taskState
    , storedDocumentCreatedAt = taskCreatedAt
    }

fromStoredTaskDocument :: TaskId -> StoredTaskDocument -> Task
fromStoredTaskDocument
  persistedTaskId
  StoredTaskDocument
    { storedDocumentTitle
    , storedDocumentNotes
    , storedDocumentState
    , storedDocumentCreatedAt
    } =
    Logic.Task
      { taskId = persistedTaskId
      , taskTitle = Logic.TaskTitle storedDocumentTitle
      , taskNotes = Logic.TaskNotes <$> storedDocumentNotes
      , taskState = fromStoredTaskState storedDocumentState
      , taskCreatedAt = storedDocumentCreatedAt
      }

toStoredReminderDocument :: Reminder -> StoredReminderDocument
toStoredReminderDocument Reminder{reminderTitle, reminderDeadline, reminderCreatedAt} =
  StoredReminderDocument
    { storedReminderVersion = 2
    , storedReminderTitle = asText reminderTitle
    , storedReminderDeadline = reminderDeadline
    , storedReminderCreatedAt = reminderCreatedAt
    }

fromStoredReminderDocument :: ReminderId -> StoredReminderDocument -> Reminder
fromStoredReminderDocument
  persistedReminderId
  StoredReminderDocument
    { storedReminderTitle
    , storedReminderDeadline
    , storedReminderCreatedAt
    } =
    Logic.Reminder
      { reminderId = persistedReminderId
      , reminderTitle = Logic.ReminderTitle storedReminderTitle
      , reminderDeadline = storedReminderDeadline
      , reminderCreatedAt = storedReminderCreatedAt
      }

hydrateTaskRow :: TaskRow -> IO Task
hydrateTaskRow row =
  case Logic.parseTaskId $ rowId row of
    Left domainError -> throwIO domainError
    Right persistedTaskId -> fromStoredTaskDocument persistedTaskId <$> decodeTaskRowDocument row

hydrateReminderRow :: ReminderRow -> IO Reminder
hydrateReminderRow row =
  case UUID.fromText $ rowReminderId row of
    Nothing -> throwIO $ userError "Could not parse reminder id"
    Just uuid ->
      fromStoredReminderDocument (ReminderId uuid) <$> decodeReminderRowDocument row

decodeTaskRowDocument :: TaskRow -> IO StoredTaskDocument
decodeTaskRowDocument row =
  case eitherDecodeStrict' $ Text.encodeUtf8 $ rowDocument row of
    Left decodeError ->
      throwIO $ userError $ "Could not decode task document: " <> decodeError
    Right document -> pure document

decodeReminderRowDocument :: ReminderRow -> IO StoredReminderDocument
decodeReminderRowDocument row =
  case eitherDecodeStrict' $ Text.encodeUtf8 $ rowReminderDocument row of
    Left decodeError ->
      throwIO $ userError $ "Could not decode reminder document: " <> decodeError
    Right document -> pure document

fromLegacy :: StoredTaskDocumentV1 -> StoredTaskDocument
fromLegacy legacyDocument =
  StoredTaskDocument
    { storedDocumentVersion = 2
    , storedDocumentTitle = storedLegacyTitle legacyDocument
    , storedDocumentNotes = storedLegacyNotes legacyDocument
    , storedDocumentState = if storedLegacyIsCompleted legacyDocument then Done else Todo
    , storedDocumentCreatedAt = storedLegacyCreatedAt legacyDocument
    }

toStoredTaskState :: Logic.TaskState -> TaskState
toStoredTaskState Logic.Todo = Todo
toStoredTaskState Logic.InProgress = InProgress
toStoredTaskState Logic.Done = Done

fromStoredTaskState :: TaskState -> Logic.TaskState
fromStoredTaskState Todo = Logic.Todo
fromStoredTaskState InProgress = Logic.InProgress
fromStoredTaskState Done = Logic.Done

encodeStoredTaskDocumentText :: StoredTaskDocument -> Text
encodeStoredTaskDocumentText =
  LazyText.toStrict
    . LazyText.decodeUtf8
    . encode

encodeStoredReminderDocumentText :: StoredReminderDocument -> Text
encodeStoredReminderDocumentText =
  LazyText.toStrict
    . LazyText.decodeUtf8
    . encode

migrateLegacyRemindersTable :: Connection -> IO ()
migrateLegacyRemindersTable connection = do
  execute_ connection "CREATE TABLE reminders_v2 (id TEXT PRIMARY KEY, doc TEXT NOT NULL)"
  execute_ connection "INSERT INTO reminders_v2 (id, doc) SELECT task_id, doc FROM reminders"
  execute_ connection "DROP TABLE reminders"
  execute_ connection "ALTER TABLE reminders_v2 RENAME TO reminders"
