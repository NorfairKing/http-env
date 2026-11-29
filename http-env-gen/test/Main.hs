module Main (main) where

import Spec (spec)
import Test.Syd

main :: IO ()
main = sydTest spec
