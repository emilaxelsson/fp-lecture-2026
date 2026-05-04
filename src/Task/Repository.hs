{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Task.Repository (
  RepoM,
  runRepoM,
  TaskState (..),
  initializeDatabase,
  listItems,
  findTask,
  insertMeeting,
  insertReminder,
  insertTask,
  updateTaskState,
) where

import Prelude hiding (id)

import Control.Exception (throwIO)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader, ReaderT, ask, runReaderT)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict')
import Data.Text (Text)
import Data.Text.Encoding qualified as Text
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
import Database.SQLite.Simple.FromField (
  FromField (fromField),
  ResultError (ConversionFailed),
  returnError,
 )
import GHC.Generics (Generic)

import JsonUtils (PrefixedConstructorsKebab (..), PrefixedFields (..), encodeAsText)
import Task.Logic.Types (Item (..), ItemId, Meeting (..), Reminder (..), Task (..))
import Task.Logic.Types qualified as Logic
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

data TaskDocument = TaskDocument
  { title :: Text
  , notes :: Maybe Text
  , state :: TaskState
  , createdAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedFields "" TaskDocument)

data ReminderDocument = ReminderDocument
  { title :: Text
  , deadline :: UTCTime
  , createdAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedFields "" ReminderDocument)

data MeetingDocument = MeetingDocument
  { title :: Text
  , startTime :: UTCTime
  , endTime :: UTCTime
  , createdAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedFields "" MeetingDocument)

data ItemKind
  = TaskKind
  | ReminderKind
  | MeetingKind
  deriving stock (Eq, Show)

data ItemRow = ItemRow
  { id :: Text
  , kind :: ItemKind
  , document :: Text
  }

instance FromField ItemKind where
  fromField f = do
    kindText <- fromField f
    case kindText :: Text of
      "task" -> pure TaskKind
      "reminder" -> pure ReminderKind
      "meeting" -> pure MeetingKind
      unknownKind -> returnError ConversionFailed f $ "Unknown item kind: " <> show unknownKind

instance FromRow ItemRow where
  fromRow = ItemRow <$> field <*> field <*> field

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

findTask :: ItemId -> RepoM (Maybe Task)
findTask id = do
  connection <- RepoM ask
  rows <-
    liftIO $
      query
        connection
        "SELECT id, kind, doc FROM items WHERE id = ? AND kind = 'task'"
        (Only (asText id))
  case rows of
    [] -> pure Nothing
    row : _ -> liftIO $ Just <$> hydrateTaskRow row

insertTask :: Task -> RepoM Task
insertTask task@Task{id} = do
  connection <- RepoM ask
  liftIO $ do
    execute
      connection
      "INSERT INTO items (id, kind, doc) VALUES (?, 'task', ?)"
      (asText id, encodeAsText $ toStoredTaskDocument task)
    pure task

insertReminder :: Reminder -> RepoM Reminder
insertReminder reminder@Reminder{id} = do
  connection <- RepoM ask
  liftIO $ do
    execute
      connection
      "INSERT INTO items (id, kind, doc) VALUES (?, 'reminder', ?)"
      ( asText id
      , encodeAsText $ toStoredReminderDocument reminder
      )
    pure reminder

insertMeeting :: Meeting -> RepoM Meeting
insertMeeting meeting@Meeting{id = persistedMeetingId} = do
  connection <- RepoM ask
  liftIO $ do
    execute
      connection
      "INSERT INTO items (id, kind, doc) VALUES (?, 'meeting', ?)"
      ( asText persistedMeetingId
      , encodeAsText $ toStoredMeetingDocument meeting
      )
    pure meeting

updateTaskState :: ItemId -> Logic.TaskState -> RepoM (Maybe Task)
updateTaskState id nextState = do
  connection <- ask
  rows <-
    liftIO $
      query
        connection
        "SELECT id, kind, doc FROM items WHERE id = ? AND kind = 'task'"
        (Only (asText id))
  case rows of
    [] -> pure Nothing
    row : _ -> liftIO $ do
      document <- decodeTaskRowDocument row
      let updatedDocument :: TaskDocument
          updatedDocument = document{state = toStoredTaskState nextState}
      execute
        connection
        "UPDATE items SET doc = ? WHERE id = ?"
        ( encodeAsText updatedDocument
        , asText id
        )
      pure $ Just $ fromStoredTaskDocument id updatedDocument

------------------------------------------------------------------------------------------
-- Local conversions
------------------------------------------------------------------------------------------

toStoredTaskDocument :: Task -> TaskDocument
toStoredTaskDocument Task{title, notes, state, createdAt} =
  TaskDocument
    { title = asText title
    , notes = asText <$> notes
    , state = toStoredTaskState state
    , createdAt = createdAt
    }

fromStoredTaskDocument :: ItemId -> TaskDocument -> Task
fromStoredTaskDocument
  id
  TaskDocument
    { title
    , notes
    , state
    , createdAt
    } =
    Logic.Task
      { id
      , title = Logic.ItemTitle title
      , notes = Logic.TaskNotes <$> notes
      , state = fromStoredTaskState state
      , createdAt
      }

toStoredReminderDocument :: Reminder -> ReminderDocument
toStoredReminderDocument Reminder{title, deadline, createdAt} =
  ReminderDocument
    { title = asText title
    , deadline
    , createdAt
    }

fromStoredReminderDocument :: ItemId -> ReminderDocument -> Reminder
fromStoredReminderDocument
  id
  ReminderDocument
    { title
    , deadline
    , createdAt
    } =
    Logic.Reminder
      { id
      , title = Logic.ItemTitle title
      , deadline
      , createdAt
      }

toStoredMeetingDocument :: Meeting -> MeetingDocument
toStoredMeetingDocument Meeting{title, startTime, endTime, createdAt} =
  MeetingDocument
    { title = asText title
    , startTime
    , endTime
    , createdAt
    }

fromStoredMeetingDocument :: ItemId -> MeetingDocument -> Meeting
fromStoredMeetingDocument
  id
  MeetingDocument
    { title
    , startTime
    , endTime
    , createdAt
    } =
    Logic.Meeting
      { id
      , title = Logic.ItemTitle title
      , startTime
      , endTime
      , createdAt
      }

hydrateItemRow :: ItemRow -> IO Item
hydrateItemRow row@ItemRow{kind} =
  case kind of
    TaskKind -> TaskItem <$> hydrateTaskRow row
    ReminderKind -> ReminderItem <$> hydrateReminderRow row
    MeetingKind -> MeetingItem <$> hydrateMeetingRow row

hydrateTaskRow :: ItemRow -> IO Task
hydrateTaskRow row@ItemRow{id} =
  case Logic.parseItemId id of
    Left domainError -> throwIO domainError
    Right id' -> fromStoredTaskDocument id' <$> decodeTaskRowDocument row

hydrateReminderRow :: ItemRow -> IO Reminder
hydrateReminderRow row@ItemRow{id} =
  case Logic.parseItemId id of
    Left domainError -> throwIO domainError
    Right id' -> fromStoredReminderDocument id' <$> decodeReminderRowDocument row

hydrateMeetingRow :: ItemRow -> IO Meeting
hydrateMeetingRow row@ItemRow{id} =
  case Logic.parseItemId id of
    Left domainError -> throwIO domainError
    Right id' -> fromStoredMeetingDocument id' <$> decodeMeetingRowDocument row

decodeTaskRowDocument :: ItemRow -> IO TaskDocument
decodeTaskRowDocument ItemRow{document} =
  case eitherDecodeStrict' $ Text.encodeUtf8 document of
    Left decodeError ->
      throwIO $ userError $ "Could not decode task document: " <> decodeError
    Right doc -> pure doc

decodeReminderRowDocument :: ItemRow -> IO ReminderDocument
decodeReminderRowDocument ItemRow{document} =
  case eitherDecodeStrict' $ Text.encodeUtf8 document of
    Left decodeError ->
      throwIO $ userError $ "Could not decode reminder document: " <> decodeError
    Right doc -> pure doc

decodeMeetingRowDocument :: ItemRow -> IO MeetingDocument
decodeMeetingRowDocument ItemRow{document} =
  case eitherDecodeStrict' $ Text.encodeUtf8 document of
    Left decodeError ->
      throwIO $ userError $ "Could not decode meeting document: " <> decodeError
    Right doc -> pure doc

toStoredTaskState :: Logic.TaskState -> TaskState
toStoredTaskState Logic.Todo = Todo
toStoredTaskState Logic.InProgress = InProgress
toStoredTaskState Logic.Done = Done

fromStoredTaskState :: TaskState -> Logic.TaskState
fromStoredTaskState Todo = Logic.Todo
fromStoredTaskState InProgress = Logic.InProgress
fromStoredTaskState Done = Logic.Done
