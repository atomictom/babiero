-- {-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TemplateHaskell #-}

module World
    ( PlayerCmds(PlayerCmds)
    , World
    , initWorld
    , updateWorld
    , playerObject
    , player
    , platforms
    , platformObject
    , commands
    , moveLeft
    , moveRight
    , jump
    , aim
    , respawn
    ) where

import           Control.Lens
import           Control.Monad.State.Strict
import qualified Graphics.Gloss             as Gloss
import           Object

type Vector = (Float, Float)

newtype Player = Player { _playerObject :: Object }
$(makeLenses ''Player)

newtype Platform = Platform { _platformObject :: Object }
$(makeLenses ''Platform)

data PlayerCmds = PlayerCmds { _moveLeft :: Bool
                             , _moveRight :: Bool
                             , _jump :: Bool
                             , _aim :: Vector
                             , _respawn :: Bool }
                             deriving (Show)
$(makeLenses ''PlayerCmds)

data Direction = MoveLeft | MoveRight | Stay

data World = World { _player    :: Player
                   , _platforms :: [Platform]
                   , _commands  :: PlayerCmds
                   , _mapSize :: (Int, Int) }
$(makeLenses ''World)

walkSpeed = 180 :: Float
jumpSpeed = 180 :: Float

initWorld :: (Int, Int) -> World
initWorld mapSize = World initPlayer platforms initInputState mapSize
  where
    initInputState :: PlayerCmds
    initInputState = PlayerCmds False False False (0, 0) False
    initPlayer :: Player
    initPlayer = spawnPlayer
    platforms :: [Platform]
    platforms = [floor, floatingPlatform, verticalPlatform]
    floor :: Platform
    floor = Platform { _platformObject = staticObject 200 10 0 0 }
    floatingPlatform :: Platform
    floatingPlatform = Platform { _platformObject = staticObject 200 10 (-100) 90 }
    verticalPlatform :: Platform
    verticalPlatform = Platform { _platformObject = staticObject 10 200 50 40 }

spawnPlayer :: Player
spawnPlayer = Player { _playerObject = staticObject 20 20 20 200 & speedY .~ -100}

respawnPlayer :: PlayerCmds -> Player -> Player
respawnPlayer cmds player
  | (cmds^.respawn) = spawnPlayer
  | otherwise = player

jumpPlayer :: PlayerCmds -> Player -> Player
jumpPlayer cmds player
  | (cmds^.jump) && (player^.playerObject.grounded) = player & playerObject.speedY .~ jumpSpeed
  | otherwise = player

walkPlayer :: PlayerCmds -> Player -> Player
walkPlayer cmds = changeSpeed (getDirection cmds)
  where
    changeSpeed :: Direction -> Player -> Player
    changeSpeed Stay player      = player & playerObject.speedX .~ 0
    changeSpeed MoveLeft player  = player & playerObject.speedX .~ -walkSpeed
    changeSpeed MoveRight player = player & playerObject.speedX .~ walkSpeed
    getDirection :: PlayerCmds -> Direction
    getDirection cmds
      | (cmds^.moveLeft) && not (cmds^.moveRight) = MoveLeft
      | not (cmds^.moveLeft) && (cmds^.moveRight) = MoveRight
      | otherwise = Stay

updateWorld :: Float -> World -> World
updateWorld time world = destroyOutOfBounds (tickPlayer world)
  where
    updatePlayerFromInput :: PlayerCmds -> Player -> Player
    updatePlayerFromInput cmds player = respawnPlayer cmds (walkPlayer cmds (jumpPlayer cmds player))
    updatedPlayer :: Player
    updatedPlayer = updatePlayerFromInput (world^.commands) (world^.player)
    staticObjects :: [Object]
    staticObjects = world^..platforms.traverse.platformObject
    tickPlayer :: World -> World
    tickPlayer world = world & player.playerObject .~ tick staticObjects (updatedPlayer^.playerObject) time
    destroyOutOfBounds :: World -> World
    destroyOutOfBounds w 
      | objectOutOfBounds (w^.player.playerObject) (w^.mapSize) = w & player .~ spawnPlayer
      | otherwise = w
    objectOutOfBounds :: Object -> (Int, Int) -> Bool
    objectOutOfBounds obj (w, h)
      | right obj < - (fromIntegral w)/2 = True
      | left obj > (fromIntegral w)/2 = True
      | top obj  < - (fromIntegral h)/2 = True
      | bottom obj > (fromIntegral h)/2 = True
      | otherwise = False
