module Main where

import Network.Wai.Handler.Warp (run)
import Database.SQLite.Simple (open, Connection)
import Servant.Server.Generic (genericServeT)

import Lecture.Task.API (server)
import Lecture.Task.Logic (runLogicM)
import Lecture.Task.Repository (TaskRepository (..), runRepositoryM)
import qualified Lecture.Task.Persistence as Persistence

main :: IO ()
main = do
  connection <- open "tasks.db"
  Persistence.initializeDatabase connection
  let repository = mkRepository connection

  putStrLn "Task service listening on http://localhost:8080"
  run 8080 (genericServeT (runRepositoryM repository . runLogicM) server)

mkRepository :: Connection -> TaskRepository IO
mkRepository connection =
  TaskRepository
    { listTasksAction = Persistence.listTasks connection
    , findTaskAction = Persistence.findTask connection
    , insertTaskAction = Persistence.insertTask connection
    , updateTaskStateAction = Persistence.updateTaskState connection
    }
