module Main where

import Circuit.Meter (Nanos (..), nShot, time, timeIO)
import Eulerproject (euler1, euler11, euler11NumHaskArray, euler14Array)
import Eulerproject.Circuits
  ( euler14Ambient,
    euler14AmbientIO,
    euler14Direct,
    euler14Step,
    euler1Circuit,
    euler1Hyper,
  )
import Prelude

-- ---------------------------------------------------------------------------
-- Helpers

report :: (Show b) => String -> Int -> Maybe ([Nanos], b) -> IO ()
report name nRuns result = case result of
  Nothing -> putStrLn $ name <> ": no timing samples (" <> show nRuns <> " runs requested)"
  Just (ts, r) -> do
    let avg = sum ts `div` fromIntegral nRuns
    putStrLn $ name <> ": " <> show r <> " (" <> show (unNanos avg) <> " ns avg over " <> show nRuns <> " runs)"

benchPure :: (Show b) => String -> Int -> (a -> b) -> a -> IO ()
benchPure name nRuns f arg = report name nRuns =<< nShot nRuns (time f) arg

benchIO :: (Show b) => String -> Int -> (Int -> IO b) -> Int -> IO ()
benchIO name nRuns action arg = do
  -- Warmup
  _ <- action arg
  report name nRuns =<< nShot nRuns (timeIO action) arg

-- ---------------------------------------------------------------------------
-- Main

runEuler14 :: Int -> Int -> IO ()
runEuler14 n nRuns = do
  putStrLn $ "=== Euler 14 variants (n=" <> show n <> ") ==="
  benchPure "euler14Array" nRuns euler14Array n
  benchPure "euler14Step" nRuns euler14Step n
  benchPure "euler14Direct" nRuns euler14Direct n
  benchPure "euler14Ambient" nRuns euler14Ambient n
  benchIO "euler14AmbientIO" nRuns euler14AmbientIO n

main :: IO ()
main = do
  let nRuns = 10

  runEuler14 100000 nRuns
  putStrLn ""
  runEuler14 1000000 3

  putStrLn ""
  putStrLn "=== Euler 1 variants ==="
  benchPure "euler1" nRuns (uncurry euler1) ([3, 5], 100000)
  benchPure "euler1Circuit" nRuns euler1Circuit ([3, 5], 100000)
  benchPure "euler1Hyper" nRuns euler1Hyper ([3, 5], 100000)

  putStrLn ""
  putStrLn "=== Euler 11 variants ==="
  benchPure "euler11" nRuns (\() -> euler11) ()
  benchPure "euler11NumHaskArray" nRuns (\() -> euler11NumHaskArray) ()
