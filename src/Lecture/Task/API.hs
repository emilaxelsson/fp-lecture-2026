{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module Lecture.Task.API
  ( CreateTaskRequest (..)
  , TaskAPI (..)
  , TaskResponse (..)
  , TaskStateDto (..)
  , UpdateTaskStateRequest (..)
  , server
  , taskApi
  )
where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import Servant
import Servant.Server.Generic (AsServerT)

import JsonUtils
import Lecture.Task.App
import Lecture.Task.Domain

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
  = TaskTodo
  | TaskInProgress
  | TaskDone
  deriving stock (Eq, Show, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (PrefixedConstructorsKebab "Task" TaskStateDto)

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
listTasksHandler = do
  repository <- asks envRepository
  tasks <- liftIO (repoListTasks repository)
  pure (map toTaskResponse tasks)

createTaskHandler :: CreateTaskRequest -> AppM TaskResponse
createTaskHandler request = do
  createCommand <- either throwDomainError pure (mkCreateTask (requestTitle request) (requestNotes request))
  repository <- asks envRepository
  currentTimeAction <- asks envClock
  uuidSupplyAction <- asks envUuidSupply

  createdAt <- liftIO currentTimeAction
  newUuid <- liftIO uuidSupplyAction
  persistedTask <- liftIO (repoInsertTask repository (createTask createdAt newUuid createCommand))
  pure (toTaskResponse persistedTask)

updateTaskStateHandler :: Text -> UpdateTaskStateRequest -> AppM TaskResponse
updateTaskStateHandler rawTaskId request = do
  parsedTaskId <- either throwDomainError pure (parseTaskId rawTaskId)
  repository <- asks envRepository
  maybeTask <- liftIO (repoUpdateTaskState repository parsedTaskId (fromTaskStateDto (requestState request)))

  case maybeTask of
    Nothing -> throwError err404
    Just task -> pure (toTaskResponse task)

toTaskResponse :: Task -> TaskResponse
toTaskResponse task =
  TaskResponse
    { responseId = taskIdText (taskId task)
    , responseTitle = taskTitleText (taskTitle task)
    , responseNotes = fmap taskNotesText (taskNotes task)
    , responseState = toTaskStateDto (taskState task)
    , responseCreatedAt = taskCreatedAt task
    }

toTaskStateDto :: TaskState -> TaskStateDto
toTaskStateDto Todo = TaskTodo
toTaskStateDto InProgress = TaskInProgress
toTaskStateDto Done = TaskDone

fromTaskStateDto :: TaskStateDto -> TaskState
fromTaskStateDto TaskTodo = Todo
fromTaskStateDto TaskInProgress = InProgress
fromTaskStateDto TaskDone = Done
