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

import JsonUtils
import Lecture.Task.App
import Lecture.Task.Domain (Task (..))
import qualified Lecture.Task.Domain as Domain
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

server :: TaskAPI (AsServerT AppM)
server =
  TaskAPI
    { listTasksRoute = listTasksHandler
    , createTaskRoute = createTaskHandler
    , updateTaskStateRoute = updateTaskStateHandler
    , frontendRoute = serveDirectoryWebApp "static"
    }

listTasksHandler :: AppM [TaskResponse]
listTasksHandler =
  map toTaskResponse <$> Domain.listTasks

createTaskHandler :: CreateTaskRequest -> AppM TaskResponse
createTaskHandler CreateTaskRequest { requestTitle, requestNotes } = do
  persistedTask <- Domain.createTask requestTitle requestNotes >>= either throwDomainError pure
  pure (toTaskResponse persistedTask)

updateTaskStateHandler :: Text -> UpdateTaskStateRequest -> AppM TaskResponse
updateTaskStateHandler rawTaskId UpdateTaskStateRequest { requestState } = do
  maybeTask <-
    Domain.updateTaskState rawTaskId (fromTaskStateDto requestState)
      >>= either throwDomainError pure

  case maybeTask of
    Nothing -> throwError err404
    Just task -> pure (toTaskResponse task)

toTaskResponse :: Domain.Task -> TaskResponse
toTaskResponse Task { taskId, taskTitle, taskNotes, taskState, taskCreatedAt } =
  TaskResponse
    { responseId = asText taskId
    , responseTitle = asText taskTitle
    , responseNotes = asText <$> taskNotes
    , responseState = toTaskStateDto taskState
    , responseCreatedAt = taskCreatedAt
    }

toTaskStateDto :: Domain.TaskState -> TaskStateDto
toTaskStateDto Domain.Todo = Todo
toTaskStateDto Domain.InProgress = InProgress
toTaskStateDto Domain.Done = Done

fromTaskStateDto :: TaskStateDto -> Domain.TaskState
fromTaskStateDto Todo = Domain.Todo
fromTaskStateDto InProgress = Domain.InProgress
fromTaskStateDto Done = Domain.Done
