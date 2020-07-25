module Main where

import qualified Graphics.Gloss                       as Gloss
import qualified Graphics.Gloss.Interface.IO.Interact as Interact

data Player = Player { posX :: Float, posY :: Float }

data Input = Input { left :: Bool, right :: Bool }
data Direction = MoveLeft | MoveRight | Stay

data World = World { player :: Player, inputState :: Input }


draw :: World -> Gloss.Picture
draw (World (Player x y) _) = Gloss.Translate x y avatar
  where
    avatar = Gloss.Circle 40


handleInput :: Interact.Event -> World -> World
handleInput (Interact.EventKey key state _ _) (World p input) = World p (process key state input)
  where
    process :: Interact.Key -> Interact.KeyState -> Input -> Input
    process (Interact.Char 'a') Interact.Up (Input _ right) = Input False right
    process (Interact.Char 'a') Interact.Down (Input _ right) = Input True right
    process (Interact.Char 'd') Interact.Up (Input left _) = Input left False
    process (Interact.Char 'd') Interact.Down (Input left _) = Input left True
    process _ _ input = input
handleInput _ world = world


update :: Float -> World -> World
update time (World player input) = World (movePlayer (getDirection input) player) input
  where
    getDirection :: Input -> Direction
    getDirection (Input True False) = MoveLeft
    getDirection (Input False True) = MoveRight
    getDirection _                  = Stay
    movePlayer :: Direction -> Player -> Player
    movePlayer Stay p = p
    movePlayer MoveLeft (Player posX posY) = Player (posX - (time * speed)) posY
    movePlayer MoveRight (Player posX posY) = Player (posX + (time * speed)) posY
    speed :: Float
    speed = 240 -- Pixels per second (I think).

initWorld :: World
initWorld = World initPlayer initInputState
  where
    initPlayer :: Player
    initPlayer = Player 30 (-10)
    initInputState :: Input
    initInputState = Input False False


main :: IO ()
main = Gloss.play display bgColor ups initWorld draw handleInput update
  where
    display = Gloss.InWindow "I am game" (800, 600) (10, 10)
    bgColor = Gloss.white
    ups = 60
