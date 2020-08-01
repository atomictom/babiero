{-# LANGUAGE TemplateHaskell #-}

module World
    ( PlayerCmds(PlayerCmds)
    , World
    , initWorld
    , updateWorld
    , playerShape
    , player
    , platforms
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

data World = World { _player    :: Player
                   , _platforms :: [Platform]
                   , _commands  :: PlayerCmds }
$(makeLenses ''World)

walkSpeed = 240 :: Float
jumpSpeed = 240 :: Float
gravity = -240 :: Float

initWorld :: World
initWorld = World initPlayer [floor, floatingPlatform] initInputState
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
    floatingPlatform :: Platform
    floatingPlatform = Platform { _platformShape = Shape { _posX = -100
                                                         , _posY = 90
                                                         , _width = 200
                                                         , _height = 5 } }


tickPlayer :: Float -> [Platform] -> Player -> Player
tickPlayer time platforms = applyGravity time platforms . movePlayer time

collidedWithPlatform :: Player -> Platform -> Bool
collidedWithPlatform player platform = collided (player^.playerShape) (platform^.platformShape)

playerGrounded :: [Platform] -> Player -> Bool
playerGrounded platforms player = any (collidedWithPlatform player) platforms

-- playerVerticalCollision :: [Platform] -> Player -> Bool
-- playerVerticalCollision = platforms player = any (collidedWithPlatform player)



jumpPlayer :: PlayerCmds -> [Platform] -> Player -> Player
jumpPlayer (PlayerCmds _ _ True) platforms player
  | playerGrounded platforms player = player & playerSpeedY .~ jumpSpeed
  | otherwise = player
jumpPlayer _ _ p = p

walkPlayer :: PlayerCmds -> [Platform] -> Player -> Player
walkPlayer cmds _ player = changeSpeed (getDirection cmds) player
  where
    changeSpeed :: Direction -> Player -> Player
    changeSpeed Stay player      = player & playerSpeedX .~ 0
    changeSpeed MoveLeft player  = player & playerSpeedX .~ -walkSpeed
    changeSpeed MoveRight player = player & playerSpeedX .~ walkSpeed
    getDirection :: PlayerCmds -> Direction
    getDirection (PlayerCmds True False _) = MoveLeft
    getDirection (PlayerCmds False True _) = MoveRight
    getDirection _                         = Stay

movePlayer :: Float -> Player -> Player
movePlayer time player = player
                       & playerShape.posX +~ player^.playerSpeedX * time
                       & playerShape.posY +~ player^.playerSpeedY * time

applyGravity :: Float -> [Platform] -> Player -> Player
applyGravity time platforms player
  | playerGrounded platforms player = player & playerSpeedY .~ 0
  | otherwise = player & playerSpeedY .~ player^.playerSpeedY + (gravity * time)

updateWorld :: Float -> World -> World
updateWorld time world = let updatedPlayer = updatePlayerFromInput (world^.commands) (world^.player) in world
                       & player .~ tickPlayer time (world^.platforms) updatedPlayer
  where
    updatePlayerFromInput :: PlayerCmds -> Player -> Player
    updatePlayerFromInput cmds player = let plats = (world^.platforms) in
                                        jumpPlayer cmds plats (walkPlayer cmds plats player)
