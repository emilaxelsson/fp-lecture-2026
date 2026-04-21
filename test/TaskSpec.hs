{-# LANGUAGE OverloadedStrings #-}

module TaskSpec (spec) where

import Data.Aeson (decode, eitherDecodeStrict', encode)
import qualified Data.ByteString as ByteString
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Lecture.Task.API
import Lecture.Task.Domain
import Lecture.Task.Generators ()
import Lecture.Task.Persistence
import Test.Hspec
import Test.Hspec.QuickCheck (prop)

spec :: Spec
spec = do
  describe "API JSON codecs" $ do
    prop "round-trips create task requests" prop_createTaskRequestRoundTrip
    prop "round-trips task responses" prop_taskResponseRoundTrip

  describe "persistence codecs" $ do
    prop "round-trips current domain tasks through the persistence document" prop_persistenceRoundTrip

    it "reads a legacy v1 task document without a migration" $ do
      fixture <- ByteString.readFile "data/seed-v1.json"
      persistedTaskId <- pureOrFail (parseTaskId "f0550825-2eb1-4024-b31d-1569596ca782")
      createdAt <- parseUtc "2026-04-21T09:00:00Z"
      expectedTask <-
        pureOrFail
          (reconstituteTask persistedTaskId "Ship lecture outline" (Just "Legacy rows stored a boolean completion flag") Done createdAt)

      document <- decodeOrFail (eitherDecodeStrict' fixture)
      fromStoredTaskDocument persistedTaskId document `shouldBe` Right expectedTask

prop_createTaskRequestRoundTrip :: CreateTaskRequest -> Bool
prop_createTaskRequestRoundTrip request = decode (encode request) == Just request

prop_taskResponseRoundTrip :: TaskResponse -> Bool
prop_taskResponseRoundTrip response = decode (encode response) == Just response

prop_persistenceRoundTrip :: Task -> Bool
prop_persistenceRoundTrip task =
  case fromStoredTaskDocument (taskId task) (toStoredTaskDocument task) of
    Left _ -> False
    Right hydratedTask -> hydratedTask == task

pureOrFail :: Either DomainError a -> IO a
pureOrFail =
  either
    (\domainError -> do
        let message = Text.unpack (domainErrorMessage domainError)
        expectationFailure message
        fail message
    )
    pure

decodeOrFail :: Either String a -> IO a
decodeOrFail =
  either
    (\message -> do
        expectationFailure message
        fail message
    )
    pure

parseUtc :: String -> IO UTCTime
parseUtc rawTimestamp = do
  maybeTimestamp <- pure (parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" rawTimestamp)
  case maybeTimestamp of
    Nothing -> do
      let message = "Could not parse timestamp: " <> rawTimestamp
      expectationFailure message
      fail message
    Just timestamp -> pure timestamp
