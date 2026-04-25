{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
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
import Data.Aeson
  ( FromJSON (parseJSON)
  , ToJSON (toJSON)
  , Value (String)
  , object
  , withObject
  , withText
  , (.:)
  , (.:?)
  , (.=)
  )
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import Lecture.Task.App
import Lecture.Task.Domain
import Servant
import Servant.Server.Generic (AsServerT)

data TaskAPI mode = TaskAPI
  { homeRoute :: mode :- Verb 'GET 302 '[JSON] (Headers '[Header "Location" Text] NoContent)
  , listTasksRoute :: mode :- "tasks" :> Get '[JSON] [TaskResponse]
  , getTaskRoute :: mode :- "tasks" :> Capture "taskId" Text :> Get '[JSON] TaskResponse
  , createTaskRoute :: mode :- "tasks" :> ReqBody '[JSON] CreateTaskRequest :> PostCreated '[JSON] TaskResponse
  , updateTaskStateRoute :: mode :- "tasks" :> Capture "taskId" Text :> "state" :> ReqBody '[JSON] UpdateTaskStateRequest :> Put '[JSON] TaskResponse
  , frontendRoute :: mode :- Raw
  }
  deriving stock (Generic)

taskApi :: Proxy (ToServantApi TaskAPI)
taskApi = Proxy

data CreateTaskRequest = CreateTaskRequest
  { requestTitle :: Text
  , requestNotes :: Maybe Text
  }
  deriving stock (Eq, Show)

data TaskStateDto
  = TaskTodo
  | TaskInProgress
  | TaskDone
  deriving stock (Eq, Show, Enum, Bounded)

data UpdateTaskStateRequest = UpdateTaskStateRequest
  { requestState :: TaskStateDto
  }
  deriving stock (Eq, Show)

data TaskResponse = TaskResponse
  { responseId :: Text
  , responseTitle :: Text
  , responseNotes :: Maybe Text
  , responseState :: TaskStateDto
  , responseCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

instance FromJSON CreateTaskRequest where
  parseJSON = withObject "CreateTaskRequest" $ \objectValue ->
    CreateTaskRequest
      <$> objectValue .: "title"
      <*> objectValue .:? "notes"

instance ToJSON CreateTaskRequest where
  toJSON request =
    object
      [ "title" .= requestTitle request
      , "notes" .= requestNotes request
      ]

instance FromJSON UpdateTaskStateRequest where
  parseJSON = withObject "UpdateTaskStateRequest" $ \objectValue ->
    UpdateTaskStateRequest
      <$> objectValue .: "state"

instance ToJSON TaskResponse where
  toJSON response =
    object
      [ "id" .= responseId response
      , "title" .= responseTitle response
      , "notes" .= responseNotes response
      , "state" .= responseState response
      , "createdAt" .= responseCreatedAt response
      ]

instance FromJSON TaskResponse where
  parseJSON = withObject "TaskResponse" $ \objectValue ->
    TaskResponse
      <$> objectValue .: "id"
      <*> objectValue .: "title"
      <*> objectValue .:? "notes"
      <*> objectValue .: "state"
      <*> objectValue .: "createdAt"

instance ToJSON TaskStateDto where
  toJSON = String . renderTaskStateDto

instance FromJSON TaskStateDto where
  parseJSON = withText "TaskStateDto" $ \rawState ->
    case rawState of
      "todo" -> pure TaskTodo
      "in-progress" -> pure TaskInProgress
      "done" -> pure TaskDone
      _ -> fail ("Unknown task state: " <> Text.unpack rawState)

server :: TaskAPI (AsServerT AppM)
server =
  TaskAPI
    { homeRoute = pure (addHeader "/index.html" NoContent)
    , listTasksRoute = listTasksHandler
    , getTaskRoute = getTaskHandler
    , createTaskRoute = createTaskHandler
    , updateTaskStateRoute = updateTaskStateHandler
    , frontendRoute = serveDirectoryWebApp "static"
    }

listTasksHandler :: AppM [TaskResponse]
listTasksHandler = do
  repository <- asks envRepository
  tasks <- liftIO (repoListTasks repository)
  pure (map toTaskResponse tasks)

getTaskHandler :: Text -> AppM TaskResponse
getTaskHandler rawTaskId = do
  parsedTaskId <- either throwDomainError pure (parseTaskId rawTaskId)
  repository <- asks envRepository
  maybeTask <- liftIO (repoFindTask repository parsedTaskId)

  case maybeTask of
    Nothing -> throwError err404
    Just task -> pure (toTaskResponse task)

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

renderTaskStateDto :: TaskStateDto -> Text
renderTaskStateDto TaskTodo = "todo"
renderTaskStateDto TaskInProgress = "in-progress"
renderTaskStateDto TaskDone = "done"
