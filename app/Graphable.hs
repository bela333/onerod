module Graphable (Graphable, sample, intersect) where

class Graphable a where
  sample :: a -> Float -> Float
  intersect :: (Float, Float) -> Float -> a -> [Float]
