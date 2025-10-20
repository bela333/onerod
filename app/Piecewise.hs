module Piecewise where

import Graphable
import Linear

data Piecewise = PLeaf Linear | PBranch (Linear, Float, Piecewise)

instance Graphable Piecewise where
  sample (PLeaf fn) = sample fn
  sample (PBranch fn) = sample fn
  intersect p r (PLeaf fn) = intersect p r fn
  intersect p r (PBranch fn) = intersect p r fn

type Diff = Float
type From = Float
type To = Float

listToPiecewise :: [Float] -> Diff -> From -> Piecewise
-- (x, u) -- (x + dx, v)
-- b = u - (v-u)*x/dx
listToPiecewise [] _ _ = PLeaf $ Linear 0 0
listToPiecewise [u] _ _ = PLeaf $ Linear 0 u
listToPiecewise [u, v] dx x = PLeaf $ Linear ((v - u) / dx) (u - (v - u) * x / dx)
listToPiecewise (u : v : rest) dx x = PBranch (Linear ((v - u) / dx) (u - (v - u) * x / dx), x + dx, listToPiecewise (v : rest) dx (x + dx))

rasterizeFunction :: (Float -> Float) -> Diff -> From -> To -> Piecewise
rasterizeFunction f diff from to = listToPiecewise [f x | x <- [from, from + diff .. to]] diff from
