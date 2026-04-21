module Main where

import Test.Hspec (hspec)
import qualified TaskSpec

main :: IO ()
main = hspec TaskSpec.spec
