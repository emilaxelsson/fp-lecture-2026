{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Lecture.Task.Domain
  ( DomainError (..)
  , MonadRepository (..)
  , Task (..)
  , TaskId (..)
  , TaskNotes (..)
  , TaskState (..)
  , TaskTitle (..)
  , listTasks
  , createTask
  , updateTaskState
  , setTaskState
  , parseTaskId
  )
where

import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import Data.UUID (UUID)
import qualified Data.UUID as UUID

import Utils (AsText (..))

newtype TaskId = TaskId { unTaskId :: UUID }
  deriving stock (Eq, Ord, Show)

newtype TaskTitle = TaskTitle { unTaskTitle :: Text }
  deriving stock (Eq, Show)
  deriving newtype (AsText)

newtype TaskNotes = TaskNotes { unTaskNotes :: Text }
  deriving stock (Eq, Show)
  deriving newtype (AsText)

instance AsText TaskId where
  asText = UUID.toText . unTaskId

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
  = InvalidTaskTitle { errorMessage :: Text }
  | InvalidTaskId { errorMessage :: Text }
  deriving stock (Eq, Show)

class Monad m => MonadRepository m where
  repoListTasksM :: m [Task]
  repoInsertTaskM :: Task -> m Task
  repoUpdateTaskStateM :: TaskId -> TaskState -> m (Maybe Task)
  currentTimeM :: m UTCTime
  nextUuidM :: m UUID

listTasks :: MonadRepository m => m [Task]
listTasks = repoListTasksM

createTask :: MonadRepository m => Text -> Maybe Text -> m (Either DomainError Task)
createTask rawTitle rawNotes =
  case mkCreateTask rawTitle rawNotes of
    Left domainError -> pure $ Left domainError
    Right command -> do
      createdAt <- currentTimeM
      newUuid <- nextUuidM
      createdTask <- repoInsertTaskM $ mkTask createdAt newUuid command
      pure $ Right createdTask

updateTaskState :: MonadRepository m => Text -> TaskState -> m (Either DomainError (Maybe Task))
updateTaskState rawTaskId nextState =
  case parseTaskId rawTaskId of
    Left domainError -> pure $ Left domainError
    Right taskId -> Right <$> repoUpdateTaskStateM taskId nextState

setTaskState :: TaskState -> Task -> Task
setTaskState nextState task = task { taskState = nextState }

mkTaskTitle :: Text -> Either DomainError TaskTitle
mkTaskTitle rawTitle
  | Text.null trimmed = Left $ InvalidTaskTitle "Task titles cannot be empty"
  | Text.length trimmed > 120 = Left $ InvalidTaskTitle "Task titles must be at most 120 characters"
  | otherwise = Right $ TaskTitle trimmed
  where
    trimmed = Text.strip rawTitle

normalizeNotes :: Maybe Text -> Maybe TaskNotes
normalizeNotes rawNotes = do
  strippedNotes <- Text.strip <$> rawNotes
  if Text.null strippedNotes then Nothing else Just (TaskNotes strippedNotes)

mkCreateTask :: Text -> Maybe Text -> Either DomainError CreateTask
mkCreateTask rawTitle rawNotes = do
  validatedTitle <- mkTaskTitle rawTitle
  pure CreateTask
    { createTaskTitle = validatedTitle
    , createTaskNotes = normalizeNotes rawNotes
    }

mkTask :: UTCTime -> UUID -> CreateTask -> Task
mkTask createdAt rawUuid CreateTask { createTaskTitle, createTaskNotes } =
  Task
    { taskId = TaskId rawUuid
    , taskTitle = createTaskTitle
    , taskNotes = createTaskNotes
    , taskState = Todo
    , taskCreatedAt = createdAt
    }

parseTaskId :: Text -> Either DomainError TaskId
parseTaskId rawTaskId =
  maybe
    (Left (InvalidTaskId "Task ids must be UUIDs"))
    (Right . TaskId)
    (UUID.fromText rawTaskId)
