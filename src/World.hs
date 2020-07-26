module World
    ( PlayerCmds(PlayerCmds)
    , World
    , initWorld
    , updateWorld
    , playerShape
    , player
    , platform
    , platformShape
    , commands
    , left
    , right
    , jump
    ) where

import qualified Graphics.Gloss as Gloss
import           Shape

data World = World { player   :: Player
                   , platform :: Platform
                   , commands :: PlayerCmds }

data PlayerCmds = PlayerCmds { left :: Bool, right :: Bool, jump :: Bool}
data Direction = MoveLeft | MoveRight | Stay

newtype Platform = Platform { platformShape :: Shape }
data Player = Player { playerShape  :: Shape
                     , playerSpeedX :: Float
                     , playerSpeedY :: Float }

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
    initInputState :: PlayerCmds
    initInputState = PlayerCmds False False False
    floor :: Platform
    floor = Platform { platformShape = Shape { posX = 0
                                             , posY = 0
                                             , width = 200
                                             , height = 5 } }

getDirection :: PlayerCmds -> Direction
getDirection (PlayerCmds True False _) = MoveLeft
getDirection (PlayerCmds False True _) = MoveRight
getDirection _                         = Stay

playerGrounded :: Player -> Platform -> Bool
playerGrounded player platform = bottom (playerShape player) - top (platformShape platform) < 1

jumpPlayer :: PlayerCmds -> Player -> Platform -> Player
jumpPlayer (PlayerCmds _ _ True) player platform
  | playerGrounded player platform = player { playerSpeedY = jumpSpeed }
  | otherwise = player
jumpPlayer _ p _ = p

walkPlayer :: Direction -> Player -> Player
walkPlayer Stay player      = player { playerSpeedX = 0 }
walkPlayer MoveLeft player  = player { playerSpeedX = -walkSpeed }
walkPlayer MoveRight player = player { playerSpeedX = walkSpeed }

updateWorld :: Float -> World -> World
updateWorld time world = world { player = tickPlayer (updatePlayerFromInput (commands world) (player world)) }
  where
    updatePlayerFromInput :: PlayerCmds -> Player -> Player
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
