module Main where

import Network.Wai.Handler.Warp (run)
import Database.SQLite.Simple (open)
import Servant.Server.Generic (genericServeT)

import Lecture.Task.API (server)
import Lecture.Task.Logic (runLogicM)
import Lecture.Task.Repository (initializeDatabase, runRepositoryM)
import Control.Monad.Reader (runReaderT)

main :: IO ()
main = do
  connection <- open "tasks.db"
  runRepositoryM connection initializeDatabase
  putStrLn "Task service listening on http://localhost:8080"
  run 8080 $ genericServeT (flip runReaderT connection . runLogicM) server
