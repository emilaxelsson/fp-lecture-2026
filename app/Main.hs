module Main where

import Control.Monad.Reader (runReaderT)
import Data.Text qualified as Text
import Database.SQLite.Simple (open, setTrace)
import Network.Wai.Handler.Warp (run)
import Servant.Server.Generic (genericServeT)

import Lecture.Task.API (server)
import Lecture.Task.Logic (runLogicM)
import Lecture.Task.Repository (initializeDatabase, runRepoM)

main :: IO ()
main = do
  connection <- open "tasks.db"
  setTrace connection $ Just $ \query -> putStrLn $ "SQL: " ++ Text.unpack query
  runRepoM connection initializeDatabase
  putStrLn "Task service listening on http://localhost:8080"
  run 8080 $ genericServeT (flip runReaderT connection . runLogicM) server
