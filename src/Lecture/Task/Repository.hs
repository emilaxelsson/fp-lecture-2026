{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- Query database from command line:
--
--     sqlite3 -json tasks.db "SELECT id, doc FROM tasks;"

module Lecture.Task.Repository
  ( StoredTaskDocument (..)
  , TaskState (..)
  , listTasks
  , findTask
  , insertTask
  , updateTaskState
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
import GHC.Generics (Generic)

import Lecture.Task.Domain (Task (..), TaskId, DomainError)
import qualified Lecture.Task.Domain as Domain
import JsonUtils (PrefixedConstructorsKebab (..), PrefixedFields (..))
import Utils (asText)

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

initializeDatabase :: Connection -> IO ()
initializeDatabase connection =
  execute_
    connection
    "CREATE TABLE IF NOT EXISTS tasks (id TEXT PRIMARY KEY, doc TEXT NOT NULL)"

toStoredTaskDocument :: Task -> StoredTaskDocument
toStoredTaskDocument Task { taskTitle, taskNotes, taskState, taskCreatedAt } =
  StoredTaskDocument
    { storedDocumentVersion = 2
    , storedDocumentTitle = asText taskTitle
    , storedDocumentNotes = asText <$> taskNotes
    , storedDocumentState = toStoredTaskState taskState
    , storedDocumentCreatedAt = taskCreatedAt
    }

fromStoredTaskDocument :: TaskId -> StoredTaskDocument -> Either DomainError Task
fromStoredTaskDocument persistedTaskId StoredTaskDocument { storedDocumentTitle, storedDocumentNotes, storedDocumentState, storedDocumentCreatedAt } =
  pure $ Domain.Task
    persistedTaskId
    (Domain.TaskTitle storedDocumentTitle)
    (Domain.TaskNotes <$> storedDocumentNotes)
    (fromStoredTaskState storedDocumentState)
    storedDocumentCreatedAt

decodeStoredTaskDocument :: Text -> Either String StoredTaskDocument
decodeStoredTaskDocument = eitherDecodeStrict' . Text.encodeUtf8

listTasks :: Connection -> IO [Task]
listTasks connection = do
  rows <- query_ connection "SELECT id, doc FROM tasks ORDER BY id"
  mapM hydrateRow rows

findTask :: Connection -> TaskId -> IO (Maybe Task)
findTask connection persistedTaskId = do
  rows <- query connection "SELECT id, doc FROM tasks WHERE id = ?" (Only (asText persistedTaskId))
  case rows of
    [] -> pure Nothing
    row : _ -> Just <$> hydrateRow row

insertTask :: Connection -> Task -> IO Task
insertTask connection task = do
  execute
    connection
    "INSERT INTO tasks (id, doc) VALUES (?, ?)"
    (asText (taskId task), encodeStoredTaskDocumentText (toStoredTaskDocument task))
  pure task

updateTaskState :: Connection -> TaskId -> Domain.TaskState -> IO (Maybe Task)
updateTaskState connection persistedTaskId nextState = do
  existingTask <- findTask connection persistedTaskId
  case existingTask of
    Nothing -> pure Nothing
    Just task -> do
      let updatedTask = Domain.setTaskState nextState task
      execute
        connection
        "UPDATE tasks SET doc = ? WHERE id = ?"
        ( encodeStoredTaskDocumentText (toStoredTaskDocument updatedTask)
        , asText persistedTaskId
        )
      pure (Just updatedTask)

hydrateRow :: TaskRow -> IO Task
hydrateRow row =
  case Domain.parseTaskId (rowId row) of
    Left domainError -> throwIO (userError (Text.unpack (Domain.errorMessage domainError)))
    Right persistedTaskId ->
      case decodeStoredTaskDocument (rowDocument row) of
        Left decodeError ->
          throwIO (userError ("Could not decode task document: " <> decodeError))
        Right document ->
          case fromStoredTaskDocument persistedTaskId document of
            Left domainError -> throwIO (userError (Text.unpack (Domain.errorMessage domainError)))
            Right task -> pure task

fromLegacy :: StoredTaskDocumentV1 -> StoredTaskDocument
fromLegacy legacyDocument =
  StoredTaskDocument
    { storedDocumentVersion = 2
    , storedDocumentTitle = storedLegacyTitle legacyDocument
    , storedDocumentNotes = storedLegacyNotes legacyDocument
    , storedDocumentState = if storedLegacyIsCompleted legacyDocument then Done else Todo
    , storedDocumentCreatedAt = storedLegacyCreatedAt legacyDocument
    }

toStoredTaskState :: Domain.TaskState -> TaskState
toStoredTaskState Domain.Todo = Todo
toStoredTaskState Domain.InProgress = InProgress
toStoredTaskState Domain.Done = Done

fromStoredTaskState :: TaskState -> Domain.TaskState
fromStoredTaskState Todo = Domain.Todo
fromStoredTaskState InProgress = Domain.InProgress
fromStoredTaskState Done = Domain.Done

encodeStoredTaskDocumentText :: StoredTaskDocument -> Text
encodeStoredTaskDocumentText =
  LazyText.toStrict
    . LazyText.decodeUtf8
    . encode
