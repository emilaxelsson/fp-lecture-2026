module Lecture.Task.API (
  server,
  taskApi,
) where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import Servant
import Servant.Server.Generic (AsServerT)

import JsonUtils (PrefixedConstructorsKebab (..), PrefixedFields (..))
import Lecture.Task.Logic (LogicM, throwDomainError)
import Lecture.Task.Logic qualified as Logic
import Lecture.Task.Logic.Types (Item (..), Reminder (..), Task (..), parseItemId)
import Lecture.Task.Logic.Types qualified as Logic
import Utils (asText)

{-

# List all items
curl -s -X GET localhost:8080/items

# List tasks
curl -s -X GET localhost:8080/tasks

# List reminders
curl -s -X GET localhost:8080/reminders

# Create task
curl -s -X POST localhost:8080/tasks \
  -H "Content-Type: application/json" \
  -d '{"title": "Prepare lecture", "notes": "Remember to show curl"}'

# Create reminder
curl -s -X POST localhost:8080/reminders \
  -H "Content-Type: application/json" \
  -d '{"title": "Send status update", "deadline": "2026-05-20T10:00:00Z"}'

# Update task state
curl -s -X PUT localhost:8080/tasks/f0550825-2eb1-4024-b31d-1569596ca782/state \
  -H "Content-Type: application/json" \
  -d '{"state": "in-progress"}'

-}

-- GET /items
-- GET /items/agenda
-- GET /tasks
-- GET /reminders
-- POST /tasks
-- POST /reminders
-- PUT /tasks/:taskId/state
data TaskAPI mode = TaskAPI
  { listItemsRoute :: mode :- "items" :> Get '[JSON] [ItemResponse]
  , listAgendaRoute :: mode :- "items" :> "agenda" :> Get '[JSON] [ItemResponse]
  , listTasksRoute :: mode :- "tasks" :> Get '[JSON] [TaskResponse]
  , listRemindersRoute :: mode :- "reminders" :> Get '[JSON] [ReminderResponse]
  , createTaskRoute
      :: mode :- "tasks" :> ReqBody '[JSON] CreateTaskRequest :> PostCreated '[JSON] TaskResponse
  , createReminderRoute
      :: mode
        :- "reminders"
          :> ReqBody '[JSON] CreateReminderRequest
          :> PostCreated '[JSON] ReminderResponse
  , updateTaskStateRoute
      :: mode
        :- "tasks"
          :> Capture "taskId" Text
          :> "state"
          :> ReqBody '[JSON] UpdateTaskStateRequest
          :> Put '[JSON] TaskResponse
  , frontendRoute :: mode :- Raw
  }
  deriving stock (Generic)

taskApi :: Proxy (ToServantApi TaskAPI)
taskApi = Proxy

data CreateTaskRequest = CreateTaskRequest
  { requestTitle :: Text
  , requestNotes :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedFields "request" CreateTaskRequest)

data CreateReminderRequest = CreateReminderRequest
  { requestTitle :: Text
  , requestDeadline :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedFields "request" CreateReminderRequest)

data TaskStateDto
  = Todo
  | InProgress
  | Done
  deriving stock (Eq, Show, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedConstructorsKebab "" TaskStateDto)

newtype UpdateTaskStateRequest = UpdateTaskStateRequest
  { requestState :: TaskStateDto
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedFields "request" UpdateTaskStateRequest)

data TaskResponse = TaskResponse
  { responseId :: Text
  , responseTitle :: Text
  , responseNotes :: Maybe Text
  , responseState :: TaskStateDto
  , responseCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedFields "response" TaskResponse)

data ReminderResponse = ReminderResponse
  { responseId :: Text
  , responseTitle :: Text
  , responseDeadline :: UTCTime
  , responseCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedFields "response" ReminderResponse)

data ItemResponse
  = ItemTask TaskResponse
  | ItemReminder ReminderResponse
  deriving stock (Eq, Show, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedConstructorsKebab "Item" ItemResponse)

server :: TaskAPI (AsServerT LogicM)
server =
  TaskAPI
    { listItemsRoute = listItemsHandler
    , listAgendaRoute = listAgendaHandler
    , listTasksRoute = listTasksHandler
    , listRemindersRoute = listRemindersHandler
    , createTaskRoute = createTaskHandler
    , createReminderRoute = createReminderHandler
    , updateTaskStateRoute = updateTaskStateHandler
    , frontendRoute = serveDirectoryWebApp "static"
    }

listItemsHandler :: LogicM [ItemResponse]
listItemsHandler = map toItemResponse <$> Logic.listItems

listAgendaHandler :: LogicM [ItemResponse]
listAgendaHandler = do
  items <- Logic.listItems
  agendaItems <- liftIO (Logic.agendaView items)
  pure (map toItemResponse agendaItems)

listTasksHandler :: LogicM [TaskResponse]
listTasksHandler = map toTaskResponse <$> Logic.listTasks

listRemindersHandler :: LogicM [ReminderResponse]
listRemindersHandler = map toReminderResponse <$> Logic.listReminders

createTaskHandler :: CreateTaskRequest -> LogicM TaskResponse
createTaskHandler CreateTaskRequest{requestTitle, requestNotes} =
  toTaskResponse <$> Logic.createTask requestTitle requestNotes

createReminderHandler :: CreateReminderRequest -> LogicM ReminderResponse
createReminderHandler CreateReminderRequest{requestTitle, requestDeadline} =
  toReminderResponse <$> Logic.createReminder requestTitle requestDeadline

updateTaskStateHandler :: Text -> UpdateTaskStateRequest -> LogicM TaskResponse
updateTaskStateHandler rawTaskId UpdateTaskStateRequest{requestState} =
  case parseItemId rawTaskId of
    Left err -> throwDomainError err
    Right parsedTaskId -> toTaskResponse <$> Logic.updateTaskState parsedTaskId (fromTaskStateDto requestState)

------------------------------------------------------------------------------------------
-- Local conversions
------------------------------------------------------------------------------------------

toItemResponse :: Logic.Item -> ItemResponse
toItemResponse (TaskItem task) = ItemTask (toTaskResponse task)
toItemResponse (ReminderItem reminder) = ItemReminder (toReminderResponse reminder)

toTaskResponse :: Logic.Task -> TaskResponse
toTaskResponse Task{taskId, taskTitle, taskNotes, taskState, taskCreatedAt} =
  TaskResponse
    { responseId = asText taskId
    , responseTitle = asText taskTitle
    , responseNotes = asText <$> taskNotes
    , responseState = toTaskStateDto taskState
    , responseCreatedAt = taskCreatedAt
    }

toReminderResponse :: Logic.Reminder -> ReminderResponse
toReminderResponse Reminder{reminderId, reminderTitle, reminderDeadline, reminderCreatedAt} =
  ReminderResponse
    { responseId = asText reminderId
    , responseTitle = asText reminderTitle
    , responseDeadline = reminderDeadline
    , responseCreatedAt = reminderCreatedAt
    }

toTaskStateDto :: Logic.TaskState -> TaskStateDto
toTaskStateDto Logic.Todo = Todo
toTaskStateDto Logic.InProgress = InProgress
toTaskStateDto Logic.Done = Done

fromTaskStateDto :: TaskStateDto -> Logic.TaskState
fromTaskStateDto Todo = Logic.Todo
fromTaskStateDto InProgress = Logic.InProgress
fromTaskStateDto Done = Logic.Done
