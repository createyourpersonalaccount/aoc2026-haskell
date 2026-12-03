module Main where

import Test.Hspec

import UnitSpec (spec)
import InspectionSpec ()

main :: IO ()
main = hspec spec
