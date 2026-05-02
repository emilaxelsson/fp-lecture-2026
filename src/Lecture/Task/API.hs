{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TypeOperators #-}

module Lecture.Task.API
  ( server
  , taskApi
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import Servant
import Servant.Server.Generic (AsServerT)

import JsonUtils (PrefixedConstructorsKebab (..), PrefixedFields (..))
import Lecture.Task.Logic (LogicM)
import qualified Lecture.Task.Logic as Logic
import Lecture.Task.Logic.Types (Task (..))
import qualified Lecture.Task.Logic.Types as Logic
import Utils (asText)

{-

# List tasks
curl -s -X GET localhost:8080/tasks

# Create task
curl -s -X POST localhost:8080/tasks \
  -H "Content-Type: application/json" \
  -d '{"title": "Prepare lecture", "notes": "Remember to show curl"}'

# Update task state
curl -s -X PUT localhost:8080/tasks/f0550825-2eb1-4024-b31d-1569596ca782/state \
  -H "Content-Type: application/json" \
  -d '{"state": "in-progress"}'

-}

data TaskAPI mode = TaskAPI
  { -- | GET /tasks
    listTasksRoute :: mode :- "tasks" :> Get '[JSON] [TaskResponse]
  , -- | POST /tasks
    createTaskRoute :: mode :- "tasks" :> ReqBody '[JSON] CreateTaskRequest :> PostCreated '[JSON] TaskResponse
  , -- | PUT /tasks/:taskId/state
    updateTaskStateRoute :: mode :- "tasks" :> Capture "taskId" Text :> "state" :> ReqBody '[JSON] UpdateTaskStateRequest :> Put '[JSON] TaskResponse
  , -- | Serve frontend
    frontendRoute :: mode :- Raw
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

server :: TaskAPI (AsServerT LogicM)
server =
  TaskAPI
    { listTasksRoute = listTasksHandler
    , createTaskRoute = createTaskHandler
    , updateTaskStateRoute = updateTaskStateHandler
    , frontendRoute = serveDirectoryWebApp "static"
    }

listTasksHandler :: LogicM [TaskResponse]
listTasksHandler = map toTaskResponse <$> Logic.listTasks

createTaskHandler :: CreateTaskRequest -> LogicM TaskResponse
createTaskHandler CreateTaskRequest { requestTitle, requestNotes } =
  toTaskResponse <$> Logic.createTask requestTitle requestNotes

updateTaskStateHandler :: Text -> UpdateTaskStateRequest -> LogicM TaskResponse
updateTaskStateHandler rawTaskId UpdateTaskStateRequest { requestState } =
  toTaskResponse <$> Logic.updateTaskState rawTaskId (fromTaskStateDto requestState)

------------------------------------------------------------------------------------------
-- Local conversions
------------------------------------------------------------------------------------------

toTaskResponse :: Logic.Task -> TaskResponse
toTaskResponse Task { taskId, taskTitle, taskNotes, taskState, taskCreatedAt } =
  TaskResponse
    { responseId = asText taskId
    , responseTitle = asText taskTitle
    , responseNotes = asText <$> taskNotes
    , responseState = toTaskStateDto taskState
    , responseCreatedAt = taskCreatedAt
    }

toTaskStateDto :: Logic.TaskState -> TaskStateDto
toTaskStateDto Logic.Todo = Todo
toTaskStateDto Logic.InProgress = InProgress
toTaskStateDto Logic.Done = Done

fromTaskStateDto :: TaskStateDto -> Logic.TaskState
fromTaskStateDto Todo = Logic.Todo
fromTaskStateDto InProgress = Logic.InProgress
fromTaskStateDto Done = Logic.Done
