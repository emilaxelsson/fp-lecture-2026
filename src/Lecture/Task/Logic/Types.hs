{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

module Lecture.Task.Logic.Types
  ( Task (..)
  , TaskId (..)
  , TaskNotes (..)
  , TaskState (..)
  , TaskTitle (..)
  , DomainError (..)
  , parseTaskId
  )
where

import Control.Exception (Exception (..))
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

data DomainError
  = InvalidTaskTitle { errorMessage :: Text }
  | InvalidTaskId { errorMessage :: Text }
  deriving stock (Eq, Show)

instance Exception DomainError where
  displayException = Text.unpack . errorMessage

parseTaskId :: Text -> Either DomainError TaskId
parseTaskId rawTaskId =
  maybe
    (Left (InvalidTaskId "Task ids must be UUIDs"))
    (Right . TaskId)
    (UUID.fromText rawTaskId)
