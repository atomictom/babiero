module Main where

import qualified Graphics.Gloss                       as Gloss
import qualified Graphics.Gloss.Interface.IO.Interact as Interact

data Player = Player { posX   :: Float
                     , posY   :: Float
                     , speedX :: Float
                     , speedY :: Float }

data Input = Input { left :: Bool, right :: Bool, jump :: Bool}
data Direction = MoveLeft | MoveRight | Stay

data World = World { player :: Player, inputState :: Input }


draw :: World -> Gloss.Picture
draw (World player _) = Gloss.Translate (posX player) (posY player) avatar
  where
    avatar = Gloss.Circle 40


handleInput :: Interact.Event -> World -> World
handleInput (Interact.EventKey key state _ _) (World p input) = World p (process key state input)
  where
    process :: Interact.Key -> Interact.KeyState -> Input -> Input
    process (Interact.Char 'a') state input = input { left = keyDown state }
    process (Interact.Char 'd') state input = input { right = keyDown state }
    process (Interact.Char 'w') state input = input { jump = keyDown state }
    process _ _ input                       = input
    keyDown :: Interact.KeyState -> Bool
    keyDown Interact.Up   = False
    keyDown Interact.Down = True
handleInput _ world = world


update :: Float -> World -> World
update time world@(World player input) = world { player = tickPlayer (updatePlayerFromInput input player) }
  where
    updatePlayerFromInput :: Input -> Player -> Player
    updatePlayerFromInput input player = jumpPlayer input (walkPlayer (getDirection input) player)
    tickPlayer :: Player -> Player
    tickPlayer = normalizePlayer . movePlayer . applyGravity
    applyGravity :: Player -> Player
    applyGravity player
      | playerGrounded player && speedY player < 0 = player { speedY = 0 }
      | otherwise = player { speedY = speedY player + (gravity * time) }
    movePlayer :: Player -> Player
    movePlayer player = player { posX = posX player + (speedX player * time)
                               , posY = posY player + (speedY player * time) }
    normalizePlayer :: Player -> Player
    normalizePlayer player
      | posY player < 0 = player { posY = 0 }
      | otherwise = player
    getDirection :: Input -> Direction
    getDirection (Input True False _) = MoveLeft
    getDirection (Input False True _) = MoveRight
    getDirection _                    = Stay
    walkPlayer :: Direction -> Player -> Player
    walkPlayer Stay p           = p { speedX = 0 }
    -- walkPlayer MoveLeft player = player { posX = posX player - (time * speedX) }
    walkPlayer MoveLeft player  = player { speedX = -walkSpeed }
    walkPlayer MoveRight player = player { speedX = walkSpeed }
    playerGrounded :: Player -> Bool
    playerGrounded player = posY player < 1
    jumpPlayer :: Input -> Player -> Player
    jumpPlayer (Input _ _ True) player
      | playerGrounded player = player { speedY = jumpSpeed }
      | otherwise = player
    jumpPlayer _ p = p
    walkSpeed :: Float
    walkSpeed = 240
    jumpSpeed :: Float
    jumpSpeed = 240
    gravity :: Float
    gravity = -240

initWorld :: World
initWorld = World initPlayer initInputState
  where
    initPlayer :: Player
    initPlayer = Player 0 0 0 0
    initInputState :: Input
    initInputState = Input False False False


main :: IO ()
main = Gloss.play display bgColor ups initWorld draw handleInput update
  where
    display = Gloss.InWindow "I am game" (800, 600) (10, 10)
    bgColor = Gloss.white
    ups = 60
