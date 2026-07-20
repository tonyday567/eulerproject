-- | Compatibility shim: old Circuit API on top of circuits v0.2.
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

import Circuit.Category (Ob)
import Circuit.Layer (Run, run)
import Circuit.Loop (Loop (..))
import Circuit.Tensor (ambient)
import Circuit.Hyper (runEither)

-- | Old Circuit GADT — now Loop.
type Circuit = Loop

-- | Old type aliases.
type Wire = Loop (,) (->)
type Step = Loop Either (->)

-- | Old reify = new run, with argument order preserved.
reify ::
  (Run (Loop t) (->), Ob (->) a, Ob (->) b) =>
  Loop t (->) a b ->
  a ->
  b
reify = run
