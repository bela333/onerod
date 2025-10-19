module Main where

import Data.Bifunctor
import Data.Functor
import Graphics.Gloss.Interface.IO.Interact

data World = World {mouse :: (Float, Float), dragging :: Bool, offset :: (Float, Float), prevMouse :: (Float, Float), state :: State, worldDistance :: Float}

cursor :: World -> (Float, Float)
cursor w =
  let scale = 1 / worldDistance w
   in -- in bimap
      --      ((fst (mouse w) -) . (* scale))
      --      ((snd (mouse w) -) . (* scale))
      --      (offset w)
      bimap
        ((fst (mouse w) / scale) -)
        ((snd (mouse w) / scale) -)
        (offset w)

-- Application area

data State = State {circles :: [(Float, Float)]} deriving (Show)

mkState :: State
mkState = State{circles = []}

onLeftClick :: World -> IO State
onLeftClick w = do
  let st = state w
  return $ st{circles = cursor w : circles st}

renderApplication :: State -> IO Picture
renderApplication st = do
  return $ Color white $ Pictures $ circles st <&> \p -> uncurry Translate p $ Circle 4

-- Application area end

render :: World -> IO Picture
render w = do
  let worldScale = 1 / worldDistance w
  Scale worldScale worldScale . uncurry Translate (offset w) <$> renderApplication (state w)

handleInput :: Event -> World -> IO World
handleInput (EventKey (MouseButton LeftButton) Down _ _) w = onLeftClick w <&> \st -> w{state = st}
handleInput (EventKey (MouseButton RightButton) Down _ _) w = return w{dragging = True}
handleInput (EventKey (MouseButton RightButton) Up _ _) w = return w{dragging = False}
handleInput (EventKey (MouseButton WheelUp) Down _ _) w = return w{worldDistance = max (worldDistance w - 0.1) 0.1}
handleInput (EventKey (MouseButton WheelDown) Down _ _) w = return w{worldDistance = worldDistance w + 0.1}
handleInput (EventMotion (mouseX, mouseY)) w = do
  let worldScale = 1 / worldDistance w
  let (mx, my) = bimap ((/ (worldScale * 2)) . (mouseX -)) ((/ (worldScale * 2)) . (mouseY -)) (prevMouse w)
  let newOffset = if dragging w then bimap (+ mx) (+ my) $ offset w else offset w
  return w{mouse = (mouseX, mouseY), prevMouse = mouse w, offset = newOffset}
handleInput ev w = return w

main :: IO ()
main = do
  let display = InWindow "OneRod" (512, 512) (0, 0)
  let world = World{mouse = (0, 0), dragging = False, offset = (0, 0), prevMouse = (0, 0), state = mkState, worldDistance = 1}
  interactIO display black world render handleInput (const $ return ())
