{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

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
  , ToJSON (toJSON)
  , Value (String)
  , eitherDecodeStrict'
  , encode
  , object
  , withObject
  , withText
  , (.:)
  , (.:?)
  , (.=)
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

data StoredTaskState
  = StoredTodo
  | StoredInProgress
  | StoredDone
  deriving stock (Eq, Show)

data StoredTaskDocument = StoredTaskDocument
  { storedDocumentVersion :: Int
  , storedDocumentTitle :: Text
  , storedDocumentNotes :: Maybe Text
  , storedDocumentState :: StoredTaskState
  , storedDocumentCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data StoredTaskDocumentV1 = StoredTaskDocumentV1
  { storedLegacyTitle :: Text
  , storedLegacyNotes :: Maybe Text
  , storedLegacyCompleted :: Bool
  , storedLegacyCreatedAt :: UTCTime
  }

data TaskRow = TaskRow
  { rowId :: Text
  , rowDocument :: Text
  }

instance FromRow TaskRow where
  fromRow = TaskRow <$> field <*> field

instance ToJSON StoredTaskState where
  toJSON = String . renderStoredTaskState

instance FromJSON StoredTaskState where
  parseJSON = withText "StoredTaskState" $ \rawState ->
    case rawState of
      "todo" -> pure StoredTodo
      "in-progress" -> pure StoredInProgress
      "done" -> pure StoredDone
      _ -> fail ("Unknown stored task state: " <> Text.unpack rawState)

instance ToJSON StoredTaskDocument where
  toJSON document =
    object
      [ "version" .= storedDocumentVersion document
      , "title" .= storedDocumentTitle document
      , "notes" .= storedDocumentNotes document
      , "state" .= storedDocumentState document
      , "createdAt" .= storedDocumentCreatedAt document
      ]

instance FromJSON StoredTaskDocument where
  parseJSON = withObject "StoredTaskDocument" $ \objectValue -> do
    maybeVersion <- objectValue .:? "version"
    case maybeVersion :: Maybe Int of
      Nothing -> fromLegacy <$> parseLegacy objectValue
      Just 1 -> fromLegacy <$> parseLegacy objectValue
      Just 2 ->
        StoredTaskDocument 2
          <$> objectValue .: "title"
          <*> objectValue .:? "notes"
          <*> objectValue .: "state"
          <*> objectValue .: "createdAt"
      Just version -> fail ("Unsupported stored task version: " <> show version)
    where
      parseLegacy objectValue =
        StoredTaskDocumentV1
          <$> objectValue .: "title"
          <*> objectValue .:? "notes"
          <*> objectValue .: "isCompleted"
          <*> objectValue .: "createdAt"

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
    , storedDocumentState = if storedLegacyCompleted legacyDocument then StoredDone else StoredTodo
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

renderStoredTaskState :: StoredTaskState -> Text
renderStoredTaskState StoredTodo = "todo"
renderStoredTaskState StoredInProgress = "in-progress"
renderStoredTaskState StoredDone = "done"

encodeStoredTaskDocumentText :: StoredTaskDocument -> Text
encodeStoredTaskDocumentText =
  LazyText.toStrict
    . LazyText.decodeUtf8
    . encode
