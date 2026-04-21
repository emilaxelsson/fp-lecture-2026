{-# OPTIONS_GHC -Wno-orphans #-}

module Lecture.Task.Generators () where

import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Calendar (Day (ModifiedJulianDay))
import Data.Time.Clock (UTCTime (UTCTime), secondsToDiffTime)
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import Data.Word (Word32)
import Lecture.Task.API
import Lecture.Task.Domain
import Test.QuickCheck

instance Arbitrary CreateTaskRequest where
  arbitrary =
    CreateTaskRequest
      <$> genReadableText
      <*> frequency [(1, pure Nothing), (3, Just <$> genReadableText)]

instance Arbitrary TaskStateDto where
  arbitrary = elements [TaskTodo, TaskInProgress, TaskDone]

instance Arbitrary TaskResponse where
  arbitrary =
    TaskResponse
      <$> (UUID.toText <$> arbitraryUuid)
      <*> genReadableText
      <*> frequency [(1, pure Nothing), (3, Just <$> genReadableText)]
      <*> arbitrary
      <*> arbitraryUtcTime

instance Arbitrary Task where
  arbitrary = do
    generatedUuid <- arbitraryUuid
    generatedTitle <- TaskTitle <$> genTaskTitleText
    generatedNotes <- frequency [(1, pure Nothing), (3, Just . TaskNotes <$> genDomainText)]
    generatedState <- elements [Todo, InProgress, Done]
    generatedCreatedAt <- arbitraryUtcTime
    pure Task
      { taskId = TaskId generatedUuid
      , taskTitle = generatedTitle
      , taskNotes = generatedNotes
      , taskState = generatedState
      , taskCreatedAt = generatedCreatedAt
      }

genReadableText :: Gen Text
genReadableText = Text.pack <$> listOf1 (elements alphabet)
  where
    alphabet = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> " -"

genDomainText :: Gen Text
genDomainText = Text.unwords <$> listOf1 genWord
  where
    genWord = Text.pack <$> listOf1 (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9']))

genTaskTitleText :: Gen Text
genTaskTitleText = suchThat genDomainText ((<= 120) . Text.length)

arbitraryUuid :: Gen UUID
arbitraryUuid = UUID.fromWords <$> arbitraryWord32 <*> arbitraryWord32 <*> arbitraryWord32 <*> arbitraryWord32

arbitraryWord32 :: Gen Word32
arbitraryWord32 = arbitrary

arbitraryUtcTime :: Gen UTCTime
arbitraryUtcTime = do
  dayNumber <- chooseInteger (60000, 65000)
  secondsSinceMidnight <- chooseInt (0, 86399)
  pure (UTCTime (ModifiedJulianDay dayNumber) (secondsToDiffTime (fromIntegral secondsSinceMidnight)))
