module Main where

import Data.Bifunctor
import Data.Functor
import Graphics.Gloss.Interface.IO.Interact

quadratic :: Float -> Float -> Float -> Maybe (Float, Float)
quadratic a b c =
  let d = b ^ (2 :: Int) - 2 * a * c
   in let r1 = (-b + sqrt (b ^ (2 :: Int) - 4 * a * c)) / (2 * a)
       in let r2 = (-b - sqrt (b ^ (2 :: Int) - 4 * a * c)) / (2 * a)
           in if d >= 0 then Just (r1, r2) else Nothing

-- Linear m b <=> y = mx + b
data Linear = Linear Float Float

class Graphable a where
  sample :: a -> Float -> Float
  intersect :: (Float, Float) -> Float -> a -> [Float]

instance Graphable Linear where
  sample (Linear m b) x = m * x + b
  intersect (o_x, o_y) r (Linear m b) =
    -- let x = quadratic (1 + m ^ 2) (2 * o_x - 2 * o_y * m + 2 * m * b) (-(r ^ 2 - (o_x ^ 2 + o_y ^ 2) + 2 * o_y * b - b ^ 2))
    let x = quadratic (1 + m ^ (2 :: Int)) (-(2 * o_x) - 2 * m * (o_y - b)) (o_x ^ (2 :: Int) + (o_y - b) ^ (2 :: Int) - r ^ (2 :: Int))
     in maybe [] (\(x1, x2) -> if x1 == x2 then [x1] else [x1, x2]) x

data World = World {mouse :: (Float, Float), dragging :: Bool, offset :: (Float, Float), prevMouse :: (Float, Float), state :: State, worldDistance :: Float}

viewportToWorld :: World -> (Float, Float) -> (Float, Float)
viewportToWorld w p =
  let worldScale = 1 / worldDistance w
   in bimap
        ((fst p / worldScale) -)
        ((snd p / worldScale) -)
        (offset w)

-- worldToViewport :: World -> (Float, Float) -> (Float, Float)
-- worldToViewport = _

cursor :: World -> (Float, Float)
cursor w = viewportToWorld w $ mouse w

-- Application area

data State = State {sampler :: Maybe (Float, Float)} deriving (Show)

mkState :: State
mkState = State{sampler = Nothing}

onLeftClick :: World -> IO State
onLeftClick w = do
  let st = state w
  return $ st{sampler = Just $ cursor w}

renderApplication :: State -> IO Picture
renderApplication st = do
  let radius = 5
  let fn = Linear 0 0
  let picker = maybe blank (\p -> color white $ uncurry translate p $ circle radius) (sampler st)
  let graph = color white $ Line $ map (\x -> (x, sample fn x)) [1 .. 100]
  let intersections = maybe blank (\p -> color red $ pictures [translate intersection (sample fn intersection) $ circleSolid 0.3 | intersection <- intersect p radius fn]) (sampler st)
  return $ picker <> graph <> intersections

-- Application area end

render :: World -> IO Picture
render w = do
  let worldScale = 1 / worldDistance w
  scale worldScale worldScale . uncurry translate (offset w) <$> renderApplication (state w)

handleInput :: Event -> World -> IO World
handleInput (EventKey (MouseButton LeftButton) Down _ _) w = onLeftClick w <&> \st -> w{state = st}
handleInput (EventKey (MouseButton RightButton) Down _ _) w = return w{dragging = True}
handleInput (EventKey (MouseButton RightButton) Up _ _) w = return w{dragging = False}
handleInput (EventKey (MouseButton WheelUp) Down _ _) w = return w{worldDistance = max (worldDistance w - 0.05) 0.05}
handleInput (EventKey (MouseButton WheelDown) Down _ _) w = return w{worldDistance = worldDistance w + 0.05}
handleInput (EventMotion (mouseX, mouseY)) w = do
  let worldScale = 1 / worldDistance w
  let (mx, my) = bimap ((/ (worldScale * 2)) . (mouseX -)) ((/ (worldScale * 2)) . (mouseY -)) (prevMouse w)
  let newOffset = if dragging w then bimap (+ mx) (+ my) $ offset w else offset w
  return w{mouse = (mouseX, mouseY), prevMouse = mouse w, offset = newOffset}
handleInput ev w = return w

main :: IO ()
main = do
  let display = InWindow "OneRod" (512, 512) (0, 0)
  let world = World{mouse = (0, 0), dragging = False, offset = (0, 0), prevMouse = (0, 0), state = mkState, worldDistance = 0.05}
  interactIO display black world render handleInput (const $ return ())
