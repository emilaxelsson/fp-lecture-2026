{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Lecture.Task.Domain
  ( CreateTask (..)
  , DomainError (..)
  , Task (..)
  , TaskId (..)
  , TaskNotes (..)
  , TaskState (..)
  , TaskTitle (..)
  , createTask
  , domainErrorMessage
  , mkCreateTask
  , mkTaskTitle
  , parseTaskId
  , reconstituteTask
  , setTaskState
  , taskIdText
  , taskIdToUUID
  , taskNotesText
  , taskTitleText
  )
where

import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import Data.UUID (UUID)
import qualified Data.UUID as UUID

newtype TaskId = TaskId { unTaskId :: UUID }
  deriving stock (Eq, Ord, Show)

newtype TaskTitle = TaskTitle { unTaskTitle :: Text }
  deriving stock (Eq, Show)

newtype TaskNotes = TaskNotes { unTaskNotes :: Text }
  deriving stock (Eq, Show)

data TaskState
  = Todo
  | InProgress
  | Done
  deriving stock (Eq, Show, Enum, Bounded)

data Task = Task
  { taskId :: TaskId
  , taskTitle :: TaskTitle
  , taskNotes :: Maybe TaskNotes
  , taskState :: TaskState
  , taskCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data CreateTask = CreateTask
  { createTaskTitle :: TaskTitle
  , createTaskNotes :: Maybe TaskNotes
  }
  deriving stock (Eq, Show)

data DomainError
  = InvalidTaskTitle Text
  | InvalidTaskId Text
  deriving stock (Eq, Show)

mkTaskTitle :: Text -> Either DomainError TaskTitle
mkTaskTitle rawTitle
  | Text.null trimmed = Left (InvalidTaskTitle "Task titles cannot be empty")
  | Text.length trimmed > 120 = Left (InvalidTaskTitle "Task titles must be at most 120 characters")
  | otherwise = Right (TaskTitle trimmed)
  where
    trimmed = Text.strip rawTitle

mkCreateTask :: Text -> Maybe Text -> Either DomainError CreateTask
mkCreateTask rawTitle rawNotes = do
  validatedTitle <- mkTaskTitle rawTitle
  pure CreateTask
    { createTaskTitle = validatedTitle
    , createTaskNotes = normalizeNotes rawNotes
    }

createTask :: UTCTime -> UUID -> CreateTask -> Task
createTask createdAt rawUuid CreateTask { createTaskTitle, createTaskNotes } =
  Task
    { taskId = TaskId rawUuid
    , taskTitle = createTaskTitle
    , taskNotes = createTaskNotes
    , taskState = Todo
    , taskCreatedAt = createdAt
    }

reconstituteTask :: TaskId -> Text -> Maybe Text -> TaskState -> UTCTime -> Either DomainError Task
reconstituteTask persistedTaskId rawTitle rawNotes persistedState createdAt = do
  validatedTitle <- mkTaskTitle rawTitle
  pure Task
    { taskId = persistedTaskId
    , taskTitle = validatedTitle
    , taskNotes = normalizeNotes rawNotes
    , taskState = persistedState
    , taskCreatedAt = createdAt
    }

setTaskState :: TaskState -> Task -> Task
setTaskState nextState task = task { taskState = nextState }

parseTaskId :: Text -> Either DomainError TaskId
parseTaskId rawTaskId =
  maybe
    (Left (InvalidTaskId "Task ids must be UUIDs"))
    (Right . TaskId)
    (UUID.fromText rawTaskId)

taskIdToUUID :: TaskId -> UUID
taskIdToUUID = unTaskId

taskIdText :: TaskId -> Text
taskIdText = UUID.toText . unTaskId

taskTitleText :: TaskTitle -> Text
taskTitleText = unTaskTitle

taskNotesText :: TaskNotes -> Text
taskNotesText = unTaskNotes

domainErrorMessage :: DomainError -> Text
domainErrorMessage (InvalidTaskTitle message) = message
domainErrorMessage (InvalidTaskId message) = message

normalizeNotes :: Maybe Text -> Maybe TaskNotes
normalizeNotes rawNotes = do
  strippedNotes <- Text.strip <$> rawNotes
  if Text.null strippedNotes then Nothing else Just (TaskNotes strippedNotes)
