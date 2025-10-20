module Linear where

import Graphable

quadratic :: Float -> Float -> Float -> Maybe (Float, Float)
quadratic a b c =
  let d = b ^ (2 :: Int) - 2 * a * c
   in let r1 = (-b + sqrt (b ^ (2 :: Int) - 4 * a * c)) / (2 * a)
       in let r2 = (-b - sqrt (b ^ (2 :: Int) - 4 * a * c)) / (2 * a)
           in if d >= 0 then Just (r1, r2) else Nothing

-- Linear m b <=> y = mx + b
data Linear = Linear Float Float

instance Graphable Linear where
  sample (Linear m b) x = m * x + b
  intersect (o_x, o_y) r (Linear m b) =
    -- let x = quadratic (1 + m ^ 2) (2 * o_x - 2 * o_y * m + 2 * m * b) (-(r ^ 2 - (o_x ^ 2 + o_y ^ 2) + 2 * o_y * b - b ^ 2))
    let x = quadratic (1 + m ^ (2 :: Int)) (-(2 * o_x) - 2 * m * (o_y - b)) (o_x ^ (2 :: Int) + (o_y - b) ^ (2 :: Int) - r ^ (2 :: Int))
     in maybe [] (\(x1, x2) -> if x1 == x2 then [x1] else [x1, x2]) x
