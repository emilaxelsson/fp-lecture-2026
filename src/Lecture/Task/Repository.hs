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
import Lecture.Task.Logic.Types (Item (..), ItemId, Reminder (..), Task (..))
import Lecture.Task.Logic.Types qualified as Logic
import Utils (asText)

{-

# List items
sqlite3 -json tasks.db "SELECT * FROM items WHERE kind = 'task'"

# List reminders
sqlite3 -json tasks.db "SELECT * FROM items WHERE kind = 'reminder'"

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

data ItemRow = ItemRow
  { rowId :: Text
  , rowKind :: Text
  , rowDocument :: Text
  }

instance FromRow ItemRow where
  fromRow = ItemRow <$> field <*> field <*> field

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
  liftIO $
    execute_
      connection
      "CREATE TABLE IF NOT EXISTS items (id TEXT PRIMARY KEY, kind TEXT NOT NULL, doc TEXT NOT NULL)"

listItems :: RepoM [Item]
listItems = do
  connection <- RepoM ask
  rows <- liftIO $ query_ connection "SELECT id, kind, doc FROM items ORDER BY id"
  liftIO $ mapM hydrateItemRow rows

listTasks :: RepoM [Task]
listTasks = do
  connection <- RepoM ask
  rows <-
    liftIO $ query_ connection "SELECT id, kind, doc FROM items WHERE kind = 'task' ORDER BY id"
  liftIO $ mapM hydrateTaskRow rows

listReminders :: RepoM [Reminder]
listReminders = do
  connection <- RepoM ask
  rows <-
    liftIO $
      query_ connection "SELECT id, kind, doc FROM items WHERE kind = 'reminder' ORDER BY id"
  liftIO $ mapM hydrateReminderRow rows

findTask :: ItemId -> RepoM (Maybe Task)
findTask persistedTaskId = do
  connection <- RepoM ask
  rows <-
    liftIO $
      query
        connection
        "SELECT id, kind, doc FROM items WHERE id = ? AND kind = 'task'"
        (Only (asText persistedTaskId))
  case rows of
    [] -> pure Nothing
    row : _ -> liftIO $ Just <$> hydrateTaskRow row

insertTask :: Task -> RepoM Task
insertTask task@Task{taskId = persistedTaskId} = do
  connection <- RepoM ask
  liftIO $ do
    execute
      connection
      "INSERT INTO items (id, kind, doc) VALUES (?, 'task', ?)"
      (asText persistedTaskId, encodeStoredTaskDocumentText (toStoredTaskDocument task))
    pure task

insertReminder :: Reminder -> RepoM Reminder
insertReminder reminder@Reminder{reminderId = persistedReminderId} = do
  connection <- RepoM ask
  liftIO $ do
    execute
      connection
      "INSERT INTO items (id, kind, doc) VALUES (?, 'reminder', ?)"
      ( asText persistedReminderId
      , encodeStoredReminderDocumentText (toStoredReminderDocument reminder)
      )
    pure reminder

updateTaskState :: ItemId -> Logic.TaskState -> RepoM (Maybe Task)
updateTaskState persistedTaskId nextState = do
  connection <- ask
  rows <-
    liftIO $
      query
        connection
        "SELECT id, kind, doc FROM items WHERE id = ? AND kind = 'task'"
        (Only (asText persistedTaskId))
  case rows of
    [] -> pure Nothing
    row : _ -> liftIO $ do
      document <- decodeTaskRowDocument row
      let updatedDocument = document{storedDocumentState = toStoredTaskState nextState}
      execute
        connection
        "UPDATE items SET doc = ? WHERE id = ?"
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

fromStoredTaskDocument :: ItemId -> StoredTaskDocument -> Task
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
      , taskTitle = Logic.ItemTitle storedDocumentTitle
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

fromStoredReminderDocument :: ItemId -> StoredReminderDocument -> Reminder
fromStoredReminderDocument
  persistedReminderId
  StoredReminderDocument
    { storedReminderTitle
    , storedReminderDeadline
    , storedReminderCreatedAt
    } =
    Logic.Reminder
      { reminderId = persistedReminderId
      , reminderTitle = Logic.ItemTitle storedReminderTitle
      , reminderDeadline = storedReminderDeadline
      , reminderCreatedAt = storedReminderCreatedAt
      }

hydrateItemRow :: ItemRow -> IO Item
hydrateItemRow row =
  case rowKind row of
    "task" -> TaskItem <$> hydrateTaskRow row
    "reminder" -> ReminderItem <$> hydrateReminderRow row
    unknownKind -> throwIO $ userError $ "Unknown item kind: " <> show unknownKind

hydrateTaskRow :: ItemRow -> IO Task
hydrateTaskRow row =
  case Logic.parseItemId $ rowId row of
    Left domainError -> throwIO domainError
    Right persistedTaskId -> fromStoredTaskDocument persistedTaskId <$> decodeTaskRowDocument row

hydrateReminderRow :: ItemRow -> IO Reminder
hydrateReminderRow row =
  case Logic.parseItemId $ rowId row of
    Left domainError -> throwIO domainError
    Right persistedTaskId -> fromStoredReminderDocument persistedTaskId <$> decodeReminderRowDocument row

decodeTaskRowDocument :: ItemRow -> IO StoredTaskDocument
decodeTaskRowDocument row =
  case eitherDecodeStrict' $ Text.encodeUtf8 $ rowDocument row of
    Left decodeError ->
      throwIO $ userError $ "Could not decode task document: " <> decodeError
    Right document -> pure document

decodeReminderRowDocument :: ItemRow -> IO StoredReminderDocument
decodeReminderRowDocument row =
  case eitherDecodeStrict' $ Text.encodeUtf8 $ rowDocument row of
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
