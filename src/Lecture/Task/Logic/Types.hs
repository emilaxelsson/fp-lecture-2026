module Lecture.Task.Logic.Types (
  Item (..),
  Reminder (..),
  Task (..),
  ItemTitle (..),
  ItemId (..),
  TaskNotes (..),
  TaskState (..),
  DomainError (..),
  parseItemId,
) where

import Control.Exception (Exception (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock (UTCTime)
import Data.UUID (UUID)
import Data.UUID qualified as UUID

import Utils (AsText (..))

newtype ItemId = ItemId {unItemId :: UUID}
  deriving stock (Eq, Ord, Show)

newtype ItemTitle = ItemTitle {unItemTitle :: Text}
  deriving stock (Eq, Show)
  deriving newtype (AsText)

newtype TaskNotes = TaskNotes {unTaskNotes :: Text}
  deriving stock (Eq, Show)
  deriving newtype (AsText)

instance AsText ItemId where
  asText = UUID.toText . unItemId

data TaskState
  = Todo
  | InProgress
  | Done
  deriving stock (Eq, Show, Enum, Bounded)

data Task = Task
  { taskId :: ItemId
  , taskTitle :: ItemTitle
  , taskNotes :: Maybe TaskNotes
  , taskState :: TaskState
  , taskCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data Reminder = Reminder
  { reminderId :: ItemId
  , reminderTitle :: ItemTitle
  , reminderDeadline :: UTCTime
  , reminderCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

data Item
  = TaskItem Task
  | ReminderItem Reminder
  deriving stock (Eq, Show)

data DomainError
  = InvalidTaskTitle {errorMessage :: Text}
  | InvalidTaskId {errorMessage :: Text}
  deriving stock (Eq, Show)

instance Exception DomainError where
  displayException = Text.unpack . errorMessage

parseItemId :: Text -> Either DomainError ItemId
parseItemId rawItemId =
  maybe
    (Left (InvalidTaskId "Item ids must be UUIDs"))
    (Right . ItemId)
    (UUID.fromText rawItemId)
