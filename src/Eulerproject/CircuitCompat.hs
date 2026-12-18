-- | Compatibility shim: old Circuit API on top of the current circuits substrate.
--
-- The old @Circuit.Loop.Loop@ GADT is now 'Knot' from "Circuit.Trace"
-- (constructor @Lift@ renamed to @Arr@; the old @Circuit.Layer@ module is
-- now "Circuit.Syntax").  The old @Circuit.Tensor.ambient@ was deleted
-- upstream (circuits 29c09d9) and is reimplemented here from the current
-- vocabulary: @strength@ threads the state wire and @outerSwap@ is the old
-- @slide@ (identical definitions at @(,)@ and 'Either').
module Eulerproject.CircuitCompat
  ( Loop (..),
    Circuit,
    Step,
    Wire,
    reify,
    ambient,
    runEither,
  )
where

import Circuit.Hyper (Hyper, HyperA (..), runHyper)
import Circuit.Syntax (Layer (run))
import Circuit.Trace (Knot (..))
import Circuit.Traced (OuterSwap (..), Strength (..), Trace (..))

-- | Old Circuit GADT — now Knot.
type Loop = Knot

-- | Old type aliases.
type Wire = Knot (,) (->)

type Step = Knot Either (->)

-- | Old Circuit type alias.
type Circuit = Knot

-- | Old reify = new run, with argument order preserved.
reify ::
  (Trace t (->)) =>
  Knot t (->) a b ->
  a ->
  b
reify = run

-- | Run the retired Hyper encoding of an Either-loop state machine.
-- 'Left' feeds back; 'Right' terminates. The initial state is injected with
-- 'Right', matching the former "Circuit.Hyper" API.
runEither :: (Either a b -> Either a c) -> b -> c
runEither f b = runHyper (encodeEither f) (Right b)

encodeEither ::
  (Either a b -> Either a c) ->
  Hyper (Either a b -> c) (Either a b -> c)
encodeEither f = h
  where
    h = HyperA $ \k s ->
      case f s of
        Right c -> c
        Left a -> invoke k h (Left a)

-- | Thread a state wire through a circuit, ambient to the feedback channel.
--
-- The old @ambient@ was @ambientBy slide@; 'outerSwap' is the substrate's
-- slide (the upstream 'Either' definitions match the old 'Braided' slide
-- equation-for-equation).  The general-arrow form of the old combinator is
-- no longer expressible — 'outerSwap' lives at arrow level, not object
-- level — so this is pinned to the @(->)@ base the exercises use.
ambient ::
  (Strength t (->)) =>
  Knot t (->) a b ->
  Knot t (->) (t s a) (t s b)
ambient (Arr f) = Arr (strength f)
ambient (Knot k) = Knot (outerSwap . strength k . outerSwap)
