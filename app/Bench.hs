module Main where

import Circuit.Meter.Time (onceK, ticksN, timeX)
import Control.Arrow (Kleisli (..))
import Control.DeepSeq (NFData)
import Eulerproject (euler1, euler11, euler11Harpie, euler14Array)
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

benchPure :: (NFData b, Show b) => String -> Int -> (a -> b) -> a -> IO ()
benchPure name nRuns f arg = do
  (t, r) <- ticksN nRuns f arg
  putStrLn $ name <> ": " <> show r <> " (" <> show t <> " ns avg over " <> show nRuns <> " runs)"

benchIO :: (Show b) => String -> Int -> (Int -> IO b) -> Int -> IO ()
benchIO name nRuns action arg = do
  -- Warmup
  _ <- action arg
  -- Time n runs, keeping the last result
  let step _ = do
        (t, r) <- onceK timeX (Kleisli (\_ -> action arg)) ()
        pure (t, r)
  results <- traverse step [1 .. nRuns]
  let ts = fst <$> results
      r = snd $ last results
      avg = sum ts `div` fromIntegral nRuns
  putStrLn $ name <> ": " <> show r <> " (" <> show avg <> " ns avg over " <> show nRuns <> " runs)"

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
  benchPure "euler11Harpie" nRuns (\() -> euler11Harpie) ()
