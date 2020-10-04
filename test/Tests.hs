{-# LANGUAGE TemplateHaskell #-}
module Main where

import qualified Object                    as Object
import           Test.QuickCheck.Arbitrary
import           Test.Tasty
import           Test.Tasty.HUnit
import           Test.Tasty.QuickCheck     (testProperty, (==>))
import           Test.Tasty.TH

main :: IO ()
main = $(defaultMainGenerator)

test_Object =
    [ testGroup "Laws"
      [ testProperty "top is greater than bottom" $
          \i ->
            let static = Object.staticObject 20 20 i i in
            Object.top static  > Object.bottom static
      ]

    , testCase "top" $
        Object.top (Object.staticObject 20 20 0 0) @?= 20
    ]
