module Main where

import Data.Bifunctor
import Data.Functor
import Graphable
import Graphics.Gloss.Interface.IO.Interact
import Linear
import Piecewise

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

data State = State {} deriving (Show)

mkState :: State
mkState = State{}

onLeftClick :: World -> IO State
onLeftClick = return . state

renderApplication :: World -> IO Picture
renderApplication w = do
  let radius = 5

  let angle = 60 * (pi / 180)
  let height = 15

  let halfWidth = height * tan (angle / 2)

  let p1 = Linear 0 0
  let p2 = Linear (tan (pi / 2 - (angle / 2))) (-(tan (pi / 2 - (angle / 2)) * 3))
  let p3 = Linear (-(tan (pi / 2 - (angle / 2)))) (tan (pi / 2 - (angle / 2)) * (3 + halfWidth) + (-(tan (pi / 2 - (angle / 2)) * 3)) - (-(tan (pi / 2 - (angle / 2)))) * (3 + halfWidth))
  let p4 = Linear 0 0
  let fn = addPiece p1 3 $ addPiece p2 (3 + halfWidth) $ addPiece p3 (3 + 2 * halfWidth) $ EndPiece p4
  let graph = color white $ Line $ map (\x -> (x, sample fn x)) [-100 .. 100]
  -- let samplePos = sampler st
  let samplePos = let x = fst $ cursor w in Just (x, sample fn x)
  let picker = maybe blank (\p -> uncurry translate p $ color white (circle radius) <> color blue (circleSolid 0.2)) samplePos
  let intersections = maybe blank (\p -> color red $ pictures [translate intersection (sample fn intersection) $ circleSolid 0.3 | intersection <- intersect p radius fn, intersection <= fst p]) samplePos
  return $ picker <> graph <> intersections

-- Application area end

render :: World -> IO Picture
render w = do
  let worldScale = 1 / worldDistance w
  scale worldScale worldScale . uncurry translate (offset w) <$> renderApplication w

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
handleInput _ w = return w

main :: IO ()
main = do
  let display = InWindow "OneRod" (512, 512) (0, 0)
  let world = World{mouse = (0, 0), dragging = False, offset = (0, 0), prevMouse = (0, 0), state = mkState, worldDistance = 0.05}
  interactIO display black world render handleInput (const $ return ())
