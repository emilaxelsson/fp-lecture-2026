module Main where

import Data.UUID.V4 (nextRandom)
import Network.Wai.Handler.Warp (run)
import Data.Time.Clock (getCurrentTime)
import Database.SQLite.Simple (open, Connection)
import Servant.Server.Generic (genericServeT)

import Lecture.Task.API (server)
import Lecture.Task.App (mkEnv, runAppM, TaskRepository (..))
import qualified Lecture.Task.Repository as Repository

main :: IO ()
main = do
  connection <- open "tasks.db"
  Repository.initializeDatabase connection
  let repository = taskRepository connection
  let env = mkEnv repository getCurrentTime nextRandom

  putStrLn "Task service listening on http://localhost:8080"
  run 8080 (genericServeT (runAppM env) server)

taskRepository :: Connection -> TaskRepository IO
taskRepository connection =
  TaskRepository
    { repoListTasks = Repository.listTasks connection
    , repoFindTask = Repository.findTask connection
    , repoInsertTask = Repository.insertTask connection
    , repoUpdateTaskState = Repository.updateTaskState connection
    }
