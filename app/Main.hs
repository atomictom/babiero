module Main where

import qualified Graphics.Gloss                       as Gloss
import qualified Graphics.Gloss.Interface.IO.Interact as Interact

data Input = Input { left :: Bool, right :: Bool, jump :: Bool}
data Direction = MoveLeft | MoveRight | Stay

data Shape = Shape { posX   :: Float
                   , posY   :: Float
                   , width  :: Float
                   , height :: Float }
newtype Platform = Platform { platformShape :: Shape }
data Player = Player { playerShape  :: Shape
                     , playerSpeedX :: Float
                     , playerSpeedY :: Float }

data World = World { player     :: Player
                   , platform   :: Platform
                   , inputState :: Input }

top :: Shape -> Float
top shape = posY shape + (height shape / 2)

bottom :: Shape -> Float
bottom shape = posY shape - (height shape / 2)

draw :: World -> Gloss.Picture
draw world = Gloss.pictures [ drawPlatform (platformShape (platform world))
                            , drawPlayer (playerShape (player world)) ]
  where
    avatar :: Float -> Gloss.Picture
    avatar = Gloss.Circle
    drawPlayer :: Shape -> Gloss.Picture
    drawPlayer (Shape x y _ height) = Gloss.Translate x y (avatar height)
    drawPlatform :: Shape -> Gloss.Picture
    drawPlatform (Shape x y width height) = Gloss.Translate x y (Gloss.rectangleSolid width height)


handleInput :: Interact.Event -> World -> World
handleInput (Interact.EventKey key state _ _) world = world { inputState = process key state (inputState world) }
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
update time world = world { player = tickPlayer (updatePlayerFromInput (inputState world) (player world)) }
  where
    updatePlayerFromInput :: Input -> Player -> Player
    updatePlayerFromInput input player = jumpPlayer input (walkPlayer (getDirection input) player) (platform world)
    tickPlayer :: Player -> Player
    tickPlayer = applyGravity . movePlayer
    applyGravity :: Player -> Player
    applyGravity player
      | playerGrounded player (platform world) = player { playerSpeedY = 0 }
      | otherwise = player { playerSpeedY = playerSpeedY player + (gravity * time) }
    movePlayer :: Player -> Player
    movePlayer player = let shape = playerShape player in
                        player { playerShape = shape { posX = posX shape + (playerSpeedX player * time)
                                                     , posY = posY shape + (playerSpeedY player * time) } }
    getDirection :: Input -> Direction
    getDirection (Input True False _) = MoveLeft
    getDirection (Input False True _) = MoveRight
    getDirection _                    = Stay
    walkPlayer :: Direction -> Player -> Player
    walkPlayer Stay player      = player { playerSpeedX = 0 }
    walkPlayer MoveLeft player  = player { playerSpeedX = -walkSpeed }
    walkPlayer MoveRight player = player { playerSpeedX = walkSpeed }
    playerGrounded :: Player -> Platform -> Bool
    playerGrounded player platform = bottom (playerShape player) - top (platformShape platform) < 1
    jumpPlayer :: Input -> Player -> Platform -> Player
    jumpPlayer (Input _ _ True) player platform
      | playerGrounded player platform = player { playerSpeedY = jumpSpeed }
      | otherwise = player
    jumpPlayer _ p _ = p
    walkSpeed :: Float
    walkSpeed = 240
    jumpSpeed :: Float
    jumpSpeed = 240
    gravity :: Float
    gravity = -240

initWorld :: World
initWorld = World initPlayer floor initInputState
  where
    initPlayer :: Player
    initPlayer = Player { playerShape = Shape { posX = 20
                                              , posY = 200
                                              , width = 20
                                              , height = 20 }
                        , playerSpeedX = 0
                        , playerSpeedY = 0 }
    initInputState :: Input
    initInputState = Input False False False
    floor :: Platform
    floor = Platform { platformShape = Shape { posX = 0
                                             , posY = 0
                                             , width = 200
                                             , height = 5 } }


main :: IO ()
main = Gloss.play display bgColor ups initWorld draw handleInput update
  where
    display = Gloss.InWindow "I am game" (800, 600) (10, 10)
    bgColor = Gloss.white
    ups = 60
