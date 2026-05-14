module Main where

import qualified Queue
import qualified Deque

main :: IO ()
main = do
  Queue.runAllTests
  Deque.runAllTests
