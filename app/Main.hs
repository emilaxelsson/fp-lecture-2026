module Main where

import Data.UUID.V4 (nextRandom)
import Lecture.Task.API (server, taskApi)
import Lecture.Task.App (Env (..), runAppM)
import Lecture.Task.Persistence (buildTaskRepository, initializeDatabase)
import Network.Wai.Handler.Warp (run)
import Servant (hoistServer, serve)
import Data.Time.Clock (getCurrentTime)
import Database.SQLite.Simple (open)

main :: IO ()
main = do
  connection <- open "tasks.db"
  initializeDatabase connection
  repository <- buildTaskRepository connection
  let env = Env
        { envRepository = repository
        , envClock = getCurrentTime
        , envUuidSupply = nextRandom
        }

  putStrLn "Task service listening on http://localhost:8080"
  run 8080 (serve taskApi (hoistServer taskApi (runAppM env) server))
