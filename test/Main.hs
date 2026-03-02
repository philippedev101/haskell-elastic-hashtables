module Main (main) where

import Test.Tasty (defaultMain, testGroup)
import qualified Test.Funnel
import qualified Test.Elastic
import qualified Test.IO

main :: IO ()
main = defaultMain $ testGroup "elastic-hashtables"
  [ Test.Funnel.tests
  , Test.Elastic.tests
  , Test.IO.tests
  ]
