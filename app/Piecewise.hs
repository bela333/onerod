module Piecewise where

import Graphable

-- invariant: forall x y z t1 t2. InPiece x t1 (InPiece y t2 z) -> t1 <= t2
data Piecewise where
  InPiece :: (Graphable a) => a -> Float -> Piecewise -> Piecewise
  EndPiece :: (Graphable a) => a -> Piecewise

addPiece :: (Graphable a) => a -> Float -> Piecewise -> Piecewise
addPiece x t1 (InPiece y t2 z) | t1 > t2 = InPiece y t2 $ addPiece x t1 z
addPiece x t1 y = InPiece x t1 y

instance Graphable Piecewise where
  sample (InPiece fn t rest) x
    | x < t = sample fn x
    | otherwise = sample rest x
  sample (EndPiece fn) x = sample fn x
  intersect p r (InPiece fn t rest) =
    let lhs = intersect p r fn
     in let rhs = intersect p r rest
         in filter (< t) lhs ++ filter (>= t) rhs
  intersect p r (EndPiece fn) = intersect p r fn
