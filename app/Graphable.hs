module Graphable where

class Graphable a where
  sample :: a -> Float -> Float
  intersect :: (Float, Float) -> Float -> a -> [Float]

instance (Graphable a, Graphable b) => Graphable (a, Float, b) where
  sample (a, t, b) x
    | x < t = sample a x
    | otherwise = sample b x
  intersect p r (a, t, b) =
    let ai = intersect p r a
     in let bi = intersect p r b
         in filter (< t) ai ++ filter (>= t) bi
