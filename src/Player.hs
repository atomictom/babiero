{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module Player
    ( Player
    , spawnPlayer
    , respawnPlayer
    , jumpPlayer
    , walkPlayer
    , grounded
    ) where

import           Control.Lens
import           Input
import           Object
import           Vector

walkSpeed = 180 :: Float
jumpSpeed = 240 :: Float

data Player = Player { _object   :: Object
                     , _grounded :: Bool }
$(makeFieldsNoPrefix ''Player)

data Direction = MoveLeft | MoveRight | Stay

spawnPlayer :: Player
spawnPlayer = Player { _object = movingObject 20 20 (20, 300) (0, -100)
                     , _grounded = False }

respawnPlayer :: Input -> Player -> Player
respawnPlayer cmds player
  | cmds^.respawn = spawnPlayer
  | otherwise = player

jumpPlayer :: Input -> Player -> Player
jumpPlayer cmds player
  | (cmds^.jump) && (player^.grounded) = player & object.vel.vec.y .~ jumpSpeed
  | otherwise = player

walkPlayer :: Input -> Player -> Player
walkPlayer cmds = changeSpeed (getDirection cmds)
  where
    changeSpeed :: Direction -> Player -> Player
    changeSpeed Stay player      = player & object.vel.vec.x .~ 0
    changeSpeed MoveLeft player  = player & object.vel.vec.x .~ -walkSpeed
    changeSpeed MoveRight player = player & object.vel.vec.x .~ walkSpeed
    getDirection :: Input -> Direction
    getDirection cmds
      | (cmds^.moveLeft) && not (cmds^.moveRight) = MoveLeft
      | not (cmds^.moveLeft) && (cmds^.moveRight) = MoveRight
      | otherwise = Stay

