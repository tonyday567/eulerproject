-- | Euler solutions ported to Circuit.
module Eulerproject.Circuits
  ( -- * Fibonacci — lazy knot (Wire)
    euler2Wire,

    -- * Collatz — iteration (Step)
    euler14Step,

    -- * Collatz — direct state threading (Step, no ambient)
    euler14Direct,

    -- * Collatz — ambient threading (Step + ambient, pure closure)
    euler14Ambient,

    -- * Collatz — ambient threading (Step + ambient, mutable memo)
    euler14AmbientIO,

    -- * Circuit folds
    sumC,
    sumH,
    anyC,
    anyH,
    euler1Circuit,
    euler1Hyper,
  )
where

import Circuit (Circuit (..), Step, Wire, ambient, reify, runEither)
import Control.Arrow (Kleisli (..), runKleisli)
import Data.Function ((&))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.IntMap.Strict qualified as IntMap
import Eulerproject (euler14Array')
import Eulerproject.Helpers (collatz, collatzStep)
import GHC.Arr qualified as Arr

-- ---------------------------------------------------------------------------
-- euler 2 — even Fibonacci (lazy knot)

-- | Sum of even Fibonacci numbers ≤ @limit@, using a lazy-knot Wire.
--
-- >>> euler2Wire 4000000
-- 4613732
euler2Wire :: Int -> Int
euler2Wire limit =
  let fibStream :: Wire () [Int]
      fibStream = Knot (Lift $ \(prev, ()) -> (1 : 2 : zipWith (+) prev (drop 1 prev), prev))
      fibs = reify fibStream ()
   in takeWhile (<= limit) fibs
        & filter even
        & sum

-- ---------------------------------------------------------------------------
-- euler 14 — longest Collatz chain (Either iteration)

-- | Starting number under @n@ with longest Collatz chain, using Step iteration.
--
-- >>> euler14Step 1000000
-- 837799
euler14Step :: Int -> Int
euler14Step n =
  let body :: Either (Int, (Int, Int)) (Int, (Int, Int)) -> Either (Int, (Int, Int)) Int
      body (Left (cur, (maxLen, best))) =
        let len = collatz cur
            (maxLen', best') = if len > maxLen then (len, cur) else (maxLen, best)
         in if cur >= n
              then Right best'
              else Left (cur + 1, (maxLen', best'))
      body (Right seed) = body (Left seed)
   in reify (Knot (Lift body)) (2, (1, 1))

-- ---------------------------------------------------------------------------
-- euler 14 — direct state threading (Step, no ambient)

-- | Starting number under @n@ with longest Collatz chain,
-- using a precomputed array passed directly in the feedback state
-- (no ambient wrapping).
--
-- >>> euler14Direct 1000000
-- 837799
euler14Direct :: Int -> Int
euler14Direct n =
  let arr = euler14Array' n

      -- State: (array, cur, maxLen, best).  Array rides the feedback channel.
      body ::
        Either (Arr.Array Int Int, Int, (Int, Int)) (Arr.Array Int Int, Int, (Int, Int)) ->
        Either (Arr.Array Int Int, Int, (Int, Int)) Int
      body (Left (a, cur, (maxLen, best))) =
        let len = a Arr.! cur
            (maxLen', best') = if len > maxLen then (len, cur) else (maxLen, best)
         in if cur >= n
              then Right best'
              else Left (a, cur + 1, (maxLen', best'))
      body (Right (a, cur, bests)) = body (Left (a, cur, bests))
   in reify (Knot (Lift body)) (arr, 2, (1, 1))

-- ---------------------------------------------------------------------------
-- euler 14 — ambient threading (Step + ambient, pure closure)

-- | Starting number under @n@ with longest Collatz chain.
-- Precomputes collatz lengths into an array,
-- then uses @ambient@ to thread the array as read-only state
-- alongside the Step iteration.
--
-- NOTE: the array is captured in a closure — the ambient state channel is
-- empty.  This demonstrates the ambient /pattern/ (type-level threading
-- via @Braided Either@) but the braid pass-through adds ~9.5% overhead
-- without moving data.  For read-only shared state, @euler14Direct@
-- (array in feedback channel) is the correct approach; ambient shines
-- when state is modifiable (growing memo table, STRef, IORef).
--
-- >>> euler14Ambient 1000000
-- 837799
euler14Ambient :: Int -> Int
euler14Ambient n =
  let arr = euler14Array' n

      -- Step body — look up collatz lengths from the precomputed array.
      body :: Either (Int, (Int, Int)) (Int, (Int, Int)) -> Either (Int, (Int, Int)) Int
      body (Left (cur, (maxLen, best))) =
        let len = arr Arr.! cur
            (maxLen', best') = if len > maxLen then (len, cur) else (maxLen, best)
         in if cur >= n
              then Right best'
              else Left (cur + 1, (maxLen', best'))
      body (Right seed) = body (Left seed)

      -- Pin the ambient state type: array threads alongside the Step.
      circuit :: Circuit (->) Either (Either (Arr.Array Int Int) (Int, (Int, Int))) (Either (Arr.Array Int Int) Int)
      circuit = ambient (Knot (Lift body))
   in case reify circuit (Right (2, (1, 1))) of
        Right result -> result
        Left _ -> error "ambient: array state leaked"

-- ---------------------------------------------------------------------------
-- euler 14 — ambient threading (Step + ambient, mutable memo)

-- | Starting number under @n@ with longest Collatz chain.
-- The ambient wire carries an 'IORef' to a growing memo table of
-- Collatz chain lengths.  The body reads the table (hitting cached
-- values when available) and writes back newly computed lengths.
--
-- This is the case where 'ambient' earns its keep: the state is
-- mutable and shared across iterations, so it cannot live in the
-- feedback channel of a pure @(->)@ circuit.
--
-- >>> euler14AmbientIO 1000000
-- 837799
euler14AmbientIO :: Int -> IO Int
euler14AmbientIO n = do
  ref <- newIORef (IntMap.singleton 1 1)
  let body ::
        Either (Int, (Int, Int)) (Int, (Int, Int)) ->
        IO (Either (Int, (Int, Int)) Int)
      body (Left (cur, (maxLen, best))) = do
        len <- collatzMemo ref cur
        let (maxLen', best') = if len > maxLen then (len, cur) else (maxLen, best)
        pure $
          if cur >= n
            then Right best'
            else Left (cur + 1, (maxLen', best'))
      body (Right s) = body (Left s)

      circuit ::
        Circuit
          (Kleisli IO)
          Either
          (Either (IORef (IntMap.IntMap Int)) (Int, (Int, Int)))
          (Either (IORef (IntMap.IntMap Int)) Int)
      circuit = ambient (Knot (Lift (Kleisli body)))
  result <- runKleisli (reify circuit) (Right (2, (1, 1)))
  case result of
    Right x -> pure x
    Left _ -> error "ambient: IORef state leaked"

-- | Memoised Collatz chain length using an 'IORef'.
collatzMemo :: IORef (IntMap.IntMap Int) -> Int -> IO Int
collatzMemo _ 1 = pure 1
collatzMemo ref x = do
  cache <- readIORef ref
  case IntMap.lookup x cache of
    Just len -> pure len
    Nothing -> do
      len <- (1 +) <$> collatzMemo ref (collatzStep x)
      modifyIORef' ref (IntMap.insert x len)
      pure len

-- ---------------------------------------------------------------------------
-- Circuit folds

-- ---------------------------------------------------------------------------
-- Circuit folds

-- | Step body for summing a list with an accumulator.
sumBody :: Either ([Int], Int) ([Int], Int) -> Either ([Int], Int) Int
sumBody (Left ([], acc)) = Right acc
sumBody (Left (x : xs, acc)) = Left (xs, acc + x)
sumBody (Right s) = sumBody (Left s)

-- | Sum a list using a Step loop (feedback holds the accumulator).
--
-- >>> reify sumC ([1, 2, 3, 4], 0)
-- 10
sumC :: Step ([Int], Int) Int
sumC = Knot $ Lift sumBody

-- | Hyper-encoded sum (avoids the Circuit GADT).
--
-- >>> sumH ([1, 2, 3, 4], 0)
-- 10
sumH :: ([Int], Int) -> Int
sumH = runEither sumBody

-- | Step body for short-circuiting OR over a list.
anyBody :: Either ([Bool], Bool) ([Bool], Bool) -> Either ([Bool], Bool) Bool
anyBody (Left ([], acc)) = Right acc
anyBody (Left (True : _, _)) = Right True
anyBody (Left (False : xs, acc)) = Left (xs, acc)
anyBody (Right s) = anyBody (Left s)

-- | Short-circuiting OR over a list using a Step loop.
--
-- >>> reify anyC ([False, False, True, False], False)
-- True
anyC :: Step ([Bool], Bool) Bool
anyC = Knot $ Lift anyBody

-- | Hyper-encoded any (avoids the Circuit GADT).
--
-- >>> anyH ([False, False, True, False], False)
-- True
anyH :: ([Bool], Bool) -> Bool
anyH = runEither anyBody

-- | Euler 1 composed from circuit folds.
--
-- For each candidate @x@ in @[0 .. limit - 1]@, build the list of
-- divisibility tests and run 'anyC' over it; then run 'sumC' over the
-- surviving candidates.
--
-- >>> euler1Circuit ([3, 5], 1000)
-- 233168
euler1Circuit :: ([Int], Int) -> Int
euler1Circuit (ns, limit) =
  let candidates = [0 .. limit - 1]
      multipleOf x n = (x `mod` n) == 0
      isMultiple x = reify anyC ([multipleOf x n | n <- ns], False)
      multiples = filter isMultiple candidates
   in reify sumC (multiples, 0)

-- | Euler 1 using Hyper-encoded folds.
--
-- >>> euler1Hyper ([3, 5], 1000)
-- 233168
euler1Hyper :: ([Int], Int) -> Int
euler1Hyper (ns, limit) =
  let candidates = [0 .. limit - 1]
      multipleOf x n = (x `mod` n) == 0
      isMultiple x = anyH ([multipleOf x n | n <- ns], False)
      multiples = filter isMultiple candidates
   in sumH (multiples, 0)
