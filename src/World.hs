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
    , left
    , right
    , jump
    ) where

import           Control.Lens
import           Control.Monad.State.Strict
import qualified Graphics.Gloss             as Gloss
import           Object

newtype Player = Player { _playerObject :: Object }
$(makeLenses ''Player)

newtype Platform = Platform { _platformObject :: Object }
$(makeLenses ''Platform)

data PlayerCmds = PlayerCmds { left :: Bool, right :: Bool, jump :: Bool}
data Direction = MoveLeft | MoveRight | Stay

data World = World { _player    :: Player
                   , _platforms :: [Platform]
                   , _commands  :: PlayerCmds }
$(makeLenses ''World)

walkSpeed = 180 :: Float
jumpSpeed = 180 :: Float

initWorld :: World
initWorld = World initPlayer [floor, floatingPlatform, verticalPlatform] initInputState
  where
    initInputState :: PlayerCmds
    initInputState = PlayerCmds False False False
    initPlayer :: Player
    initPlayer = Player { _playerObject = staticObject 20 20 20 200 & speedY .~ -100}
    floor :: Platform
    floor = Platform { _platformObject = staticObject 200 10 0 0 }
    floatingPlatform :: Platform
    floatingPlatform = Platform { _platformObject = staticObject 200 10 (-100) 90 }
    verticalPlatform :: Platform
    verticalPlatform = Platform { _platformObject = staticObject 10 200 50 40 }

jumpPlayer :: PlayerCmds -> [Platform] -> Player -> Player
jumpPlayer (PlayerCmds _ _ True) platforms player
  | player^.playerObject.grounded = player & playerObject.speedY .~ jumpSpeed
  | otherwise = player
jumpPlayer _ _ p = p

walkPlayer :: PlayerCmds -> [Platform] -> Player -> Player
walkPlayer cmds _ = changeSpeed (getDirection cmds)
  where
    changeSpeed :: Direction -> Player -> Player
    changeSpeed Stay player      = player & playerObject.speedX .~ 0
    changeSpeed MoveLeft player  = player & playerObject.speedX .~ -walkSpeed
    changeSpeed MoveRight player = player & playerObject.speedX .~ walkSpeed
    getDirection :: PlayerCmds -> Direction
    getDirection (PlayerCmds True False _) = MoveLeft
    getDirection (PlayerCmds False True _) = MoveRight
    getDirection _                         = Stay

updateWorld :: Float -> World -> World
updateWorld time world = let updatedPlayer = updatePlayerFromInput (world^.commands) (world^.player) in
                       world
                       & player.playerObject .~ tick staticObjects (updatedPlayer^.playerObject) time
  where
    updatePlayerFromInput :: PlayerCmds -> Player -> Player
    updatePlayerFromInput cmds player = let plats = (world^.platforms) in
                                        walkPlayer cmds plats (jumpPlayer cmds plats player)
    staticObjects :: [Object]
    staticObjects = world^..platforms.traverse.platformObject
