{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Lecture.Task.Repository
  ( RepoM
  , runRepoM
  , TaskState (..)
  , initializeDatabase
  , listTasks
  , findTask
  , insertTask
  , updateTaskState
  )
where

import Control.Exception (throwIO)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader, ReaderT, ask, runReaderT)
import Data.Aeson
  ( FromJSON (parseJSON)
  , ToJSON
  , Value (Object)
  , eitherDecodeStrict'
  , encode
  , withObject
  , (.:?)
  )
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Encoding as LazyText
import Data.Time.Clock (UTCTime)
import Database.SQLite.Simple
  ( Connection
  , FromRow (fromRow)
  , Only (Only)
  , execute
  , execute_
  , field
  , query
  , query_
  )
import GHC.Generics (Generic)

import Lecture.Task.Logic.Types (Task (..), TaskId)
import qualified Lecture.Task.Logic.Types as Logic
import JsonUtils (PrefixedConstructorsKebab (..), PrefixedFields (..))
import Utils (asText)

{-

# List tasks
sqlite3 -json tasks.db "SELECT id, doc FROM tasks"

-}

newtype RepoM a = RepoM { unRepoM :: ReaderT Connection IO a }
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader Connection)

runRepoM :: Connection -> RepoM a -> IO a
runRepoM connection action = runReaderT (unRepoM action) connection

data TaskState
  = Todo
  | InProgress
  | Done
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedConstructorsKebab "" TaskState      )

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

data TaskRow = TaskRow
  { rowId :: Text
  , rowDocument :: Text
  }

instance FromRow TaskRow where
  fromRow = TaskRow <$> field <*> field

instance FromJSON StoredTaskDocument where
  parseJSON = withObject "StoredTaskDocument" $ \objectValue -> do
    maybeVersion <- objectValue .:? "version"
    case maybeVersion :: Maybe Int of
      Nothing -> fromLegacy <$> parseLegacy objectValue
      Just 1 -> fromLegacy <$> parseLegacy objectValue
      Just 2 -> do
        PrefixedFields document <- parseJSON @(PrefixedFields "storedDocument" StoredTaskDocument) (Object objectValue)
        pure document
      Just version -> fail ("Unsupported stored task version: " <> show version)
    where
      parseLegacy objectValue = do
        PrefixedFields legacyDocument <- parseJSON @(PrefixedFields "storedLegacy" StoredTaskDocumentV1) (Object objectValue)
        pure legacyDocument

initializeDatabase :: RepoM ()
initializeDatabase = do
  connection <- RepoM ask
  liftIO $ execute_
    connection
    "CREATE TABLE IF NOT EXISTS tasks (id TEXT PRIMARY KEY, doc TEXT NOT NULL)"

listTasks :: RepoM [Task]
listTasks = do
  connection <- RepoM ask
  rows <- liftIO $ query_ connection "SELECT id, doc FROM tasks ORDER BY id"
  liftIO $ mapM hydrateRow rows

findTask :: TaskId -> RepoM (Maybe Task)
findTask persistedTaskId = do
  connection <- RepoM ask
  rows <- liftIO $ query connection "SELECT id, doc FROM tasks WHERE id = ?" (Only (asText persistedTaskId))
  case rows of
    [] -> pure Nothing
    row : _ -> liftIO $ Just <$> hydrateRow row

insertTask :: Task -> RepoM Task
insertTask task = do
  connection <- RepoM ask
  liftIO $ do
    execute
      connection
      "INSERT INTO tasks (id, doc) VALUES (?, ?)"
      (asText (taskId task), encodeStoredTaskDocumentText (toStoredTaskDocument task))
    pure task

updateTaskState :: TaskId -> Logic.TaskState -> RepoM (Maybe Task)
updateTaskState persistedTaskId nextState = do
  connection <- ask
  rows <- liftIO $ query connection "SELECT id, doc FROM tasks WHERE id = ?" (Only (asText persistedTaskId))
  case rows of
    [] -> pure Nothing
    row : _ -> liftIO $ do
      document <- decodeTaskRowDocument row
      let updatedDocument = document { storedDocumentState = toStoredTaskState nextState }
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
toStoredTaskDocument Task { taskTitle, taskNotes, taskState, taskCreatedAt } =
  StoredTaskDocument
    { storedDocumentVersion = 2
    , storedDocumentTitle = asText taskTitle
    , storedDocumentNotes = asText <$> taskNotes
    , storedDocumentState = toStoredTaskState taskState
    , storedDocumentCreatedAt = taskCreatedAt
    }

fromStoredTaskDocument :: TaskId -> StoredTaskDocument -> Task
fromStoredTaskDocument persistedTaskId StoredTaskDocument { storedDocumentTitle, storedDocumentNotes, storedDocumentState, storedDocumentCreatedAt } =
  Logic.Task
    { taskId = persistedTaskId
    , taskTitle = Logic.TaskTitle storedDocumentTitle
    , taskNotes = Logic.TaskNotes <$> storedDocumentNotes
    , taskState = fromStoredTaskState storedDocumentState
    , taskCreatedAt = storedDocumentCreatedAt
    }

hydrateRow :: TaskRow -> IO Task
hydrateRow row =
  case Logic.parseTaskId $ rowId row of
    Left domainError -> throwIO domainError
    Right persistedTaskId -> fromStoredTaskDocument persistedTaskId <$> decodeTaskRowDocument row

decodeTaskRowDocument :: TaskRow -> IO StoredTaskDocument
decodeTaskRowDocument row =
  case eitherDecodeStrict' $ Text.encodeUtf8 $ rowDocument row of
    Left decodeError ->
      throwIO $ userError $ "Could not decode task document: " <> decodeError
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
