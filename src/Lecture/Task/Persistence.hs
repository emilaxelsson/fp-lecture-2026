{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Lecture.Task.Persistence
  ( StoredTaskDocument (..)
  , StoredTaskState (..)
  , buildTaskRepository
  , decodeStoredTaskDocument
  , fromStoredTaskDocument
  , initializeDatabase
  , toStoredTaskDocument
  )
where

import Control.Exception (throwIO)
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
import qualified Data.Text as Text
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
import Lecture.Task.App (TaskRepository (..))
import Lecture.Task.Domain
import JsonUtils (PrefixedConstructorsKebab (..), PrefixedFields (..))
import GHC.Generics (Generic)

data StoredTaskState
  = StoredTodo
  | StoredInProgress
  | StoredDone
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedConstructorsKebab "Stored" StoredTaskState)

data StoredTaskDocument = StoredTaskDocument
  { storedDocumentVersion :: Int
  , storedDocumentTitle :: Text
  , storedDocumentNotes :: Maybe Text
  , storedDocumentState :: StoredTaskState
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

initializeDatabase :: Connection -> IO ()
initializeDatabase connection =
  execute_
    connection
    "CREATE TABLE IF NOT EXISTS tasks (id TEXT PRIMARY KEY, doc TEXT NOT NULL)"

buildTaskRepository :: Connection -> IO (TaskRepository IO)
buildTaskRepository connection =
  pure TaskRepository
    { repoListTasks = listTasks connection
    , repoFindTask = findTask connection
    , repoInsertTask = insertTask connection
    , repoUpdateTaskState = updateTaskState connection
    }

toStoredTaskDocument :: Task -> StoredTaskDocument
toStoredTaskDocument task =
  StoredTaskDocument
    { storedDocumentVersion = 2
    , storedDocumentTitle = taskTitleText (taskTitle task)
    , storedDocumentNotes = fmap taskNotesText (taskNotes task)
    , storedDocumentState = toStoredTaskState (taskState task)
    , storedDocumentCreatedAt = taskCreatedAt task
    }

fromStoredTaskDocument :: TaskId -> StoredTaskDocument -> Either DomainError Task
fromStoredTaskDocument persistedTaskId document =
  reconstituteTask
    persistedTaskId
    (storedDocumentTitle document)
    (storedDocumentNotes document)
    (fromStoredTaskState (storedDocumentState document))
    (storedDocumentCreatedAt document)

decodeStoredTaskDocument :: Text -> Either String StoredTaskDocument
decodeStoredTaskDocument = eitherDecodeStrict' . Text.encodeUtf8

listTasks :: Connection -> IO [Task]
listTasks connection = do
  rows <- query_ connection "SELECT id, doc FROM tasks ORDER BY id"
  mapM hydrateRow rows

findTask :: Connection -> TaskId -> IO (Maybe Task)
findTask connection persistedTaskId = do
  rows <- query connection "SELECT id, doc FROM tasks WHERE id = ?" (Only (taskIdText persistedTaskId))
  case rows of
    [] -> pure Nothing
    row : _ -> Just <$> hydrateRow row

insertTask :: Connection -> Task -> IO Task
insertTask connection task = do
  execute
    connection
    "INSERT INTO tasks (id, doc) VALUES (?, ?)"
    (taskIdText (taskId task), encodeStoredTaskDocumentText (toStoredTaskDocument task))
  pure task

updateTaskState :: Connection -> TaskId -> TaskState -> IO (Maybe Task)
updateTaskState connection persistedTaskId nextState = do
  existingTask <- findTask connection persistedTaskId
  case existingTask of
    Nothing -> pure Nothing
    Just task -> do
      let updatedTask = setTaskState nextState task
      execute
        connection
        "UPDATE tasks SET doc = ? WHERE id = ?"
        ( encodeStoredTaskDocumentText (toStoredTaskDocument updatedTask)
        , taskIdText persistedTaskId
        )
      pure (Just updatedTask)

hydrateRow :: TaskRow -> IO Task
hydrateRow row =
  case parseTaskId (rowId row) of
    Left domainError -> throwIO (userError (Text.unpack (domainErrorMessage domainError)))
    Right persistedTaskId ->
      case decodeStoredTaskDocument (rowDocument row) of
        Left decodeError ->
          throwIO (userError ("Could not decode task document: " <> decodeError))
        Right document ->
          case fromStoredTaskDocument persistedTaskId document of
            Left domainError -> throwIO (userError (Text.unpack (domainErrorMessage domainError)))
            Right task -> pure task

fromLegacy :: StoredTaskDocumentV1 -> StoredTaskDocument
fromLegacy legacyDocument =
  StoredTaskDocument
    { storedDocumentVersion = 2
    , storedDocumentTitle = storedLegacyTitle legacyDocument
    , storedDocumentNotes = storedLegacyNotes legacyDocument
    , storedDocumentState = if storedLegacyIsCompleted legacyDocument then StoredDone else StoredTodo
    , storedDocumentCreatedAt = storedLegacyCreatedAt legacyDocument
    }

toStoredTaskState :: TaskState -> StoredTaskState
toStoredTaskState Todo = StoredTodo
toStoredTaskState InProgress = StoredInProgress
toStoredTaskState Done = StoredDone

fromStoredTaskState :: StoredTaskState -> TaskState
fromStoredTaskState StoredTodo = Todo
fromStoredTaskState StoredInProgress = InProgress
fromStoredTaskState StoredDone = Done

encodeStoredTaskDocumentText :: StoredTaskDocument -> Text
encodeStoredTaskDocumentText =
  LazyText.toStrict
    . LazyText.decodeUtf8
    . encode
