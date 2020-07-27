{-# LANGUAGE TemplateHaskell #-}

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

import           Control.Lens
import           Control.Monad.State.Strict
import qualified Graphics.Gloss             as Gloss
import           Shape

data Player = Player { _playerShape  :: Shape
                     , _playerSpeedX :: Float
                     , _playerSpeedY :: Float }
$(makeLenses ''Player)

newtype Platform = Platform { _platformShape :: Shape }
$(makeLenses ''Platform)

data PlayerCmds = PlayerCmds { left :: Bool, right :: Bool, jump :: Bool}
data Direction = MoveLeft | MoveRight | Stay

data World = World { _player   :: Player
                   , _platform :: Platform
                   , _commands :: PlayerCmds }
$(makeLenses ''World)

walkSpeed = 240 :: Float
jumpSpeed = 240 :: Float
gravity = -240 :: Float

initWorld :: World
initWorld = World initPlayer floor initInputState
  where
    initInputState :: PlayerCmds
    initInputState = PlayerCmds False False False
    initPlayer :: Player
    initPlayer = Player { _playerShape = Shape { _posX = 20
                                               , _posY = 200
                                               , _width = 20
                                               , _height = 20 }
                        , _playerSpeedX = 0
                        , _playerSpeedY = 0 }
    floor :: Platform
    floor = Platform { _platformShape = Shape { _posX = 0
                                              , _posY = 0
                                              , _width = 200
                                              , _height = 5 } }

getDirection :: PlayerCmds -> Direction
getDirection (PlayerCmds True False _) = MoveLeft
getDirection (PlayerCmds False True _) = MoveRight
getDirection _                         = Stay

tickPlayer :: Float -> Platform -> Player -> Player
tickPlayer time platform = applyGravity time platform . movePlayer time

playerGrounded :: Player -> Platform -> Bool
playerGrounded player platform = collided (player^.playerShape) (platform^.platformShape)

jumpPlayer :: PlayerCmds -> Player -> Platform -> Player
jumpPlayer (PlayerCmds _ _ True) player platform
  | playerGrounded player platform = player & playerSpeedY .~ jumpSpeed
  | otherwise = player
jumpPlayer _ p _ = p

walkPlayer :: Direction -> Player -> Player
walkPlayer Stay player      = player & playerSpeedX .~ 0
walkPlayer MoveLeft player  = player & playerSpeedX .~ -walkSpeed
walkPlayer MoveRight player = player & playerSpeedX .~ walkSpeed

movePlayer :: Float -> Player -> Player
movePlayer time player = player
                       & playerShape.posX +~ player^.playerSpeedX * time
                       & playerShape.posY +~ player^.playerSpeedY * time

applyGravity :: Float -> Platform -> Player -> Player
applyGravity time platform player
  | playerGrounded player platform = player & playerSpeedY .~ 0
  | otherwise = player & playerSpeedY .~ player^.playerSpeedY + (gravity * time)

updateWorld :: Float -> World -> World
updateWorld time world = let updatedPlayer = updatePlayerFromInput (world^.commands) (world^.player) in world
                       & player .~ tickPlayer time (world^.platform) updatedPlayer
  where
    updatePlayerFromInput :: PlayerCmds -> Player -> Player
    updatePlayerFromInput input player = jumpPlayer input (walkPlayer (getDirection input) player) (world^.platform)
