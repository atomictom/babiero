{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TemplateHaskell       #-}

module World
    ( PlayerCmds(PlayerCmds)
    , Tile
    , TileType(..)
    , World
    , initWorld
    , updateWorld
    , playerObject
    , player
    , platforms
    , platformObject
    , tiles
    , tileObject
    , tileType
    , images
    , projectiles
    , projectileObject
    , commands
    , moveLeft
    , moveRight
    , exit
    , jump
    , aim
    , respawn
    , shoot
    ) where

import           Control.Lens
import           Control.Monad
import           Control.Monad.State.Strict
import qualified Data.IntMap.Strict         as IntMap
import           Data.Maybe                 (catMaybes)
import qualified Graphics.Gloss             as Gloss
import qualified Graphics.Gloss.Data.Vector as V
import           Object
import           System.Exit                (exitSuccess)

type Time = Float
type Vector = (Float, Float)

newtype Player = Player { _playerObject :: Object }
$(makeLenses ''Player)

newtype Platform = Platform { _platformObject :: Object }
$(makeLenses ''Platform)

data Projectile = Projectile { _projectileObject :: Object
                             , _age              :: Time }
$(makeLenses ''Projectile)

data TileType = Stone | Dirt deriving Enum

data Tile = Tile { _tileType   :: TileType
                 , _tileObject :: Object }
$(makeLenses ''Tile)

data PlayerCmds = PlayerCmds { _moveLeft  :: Bool
                             , _moveRight :: Bool
                             , _jump      :: Bool
                             , _exit      :: Bool
                             , _aim       :: Vector
                             , _respawn   :: Bool
                             , _shoot     :: Bool }
                             deriving (Show)
$(makeLenses ''PlayerCmds)

data Direction = MoveLeft | MoveRight | Stay

data World = World { _player      :: Player
                   , _platforms   :: [Platform]
                   , _tiles       :: [Tile]
                   , _commands    :: PlayerCmds
                   , _mapSize     :: (Int, Int)
                   , _projectiles :: [Projectile]
                   , _images      :: IntMap.IntMap Gloss.Picture }
$(makeLenses ''World)

walkSpeed = 180 :: Float
jumpSpeed = 180 :: Float
tileSize = 20 :: Float

initWorld :: (Int, Int) -> World
initWorld mapSize = World initPlayer platforms tiles initInputState mapSize [] IntMap.empty
  where
    initInputState :: PlayerCmds
    initInputState = PlayerCmds False False False False (0, 0) False False
    initPlayer :: Player
    initPlayer = spawnPlayer
    platforms :: [Platform]
    platforms = [floor, floatingPlatform, verticalPlatform]
    tiles :: [Tile]
    tiles = map (mkTile Stone) [(-120, -60), (-100, -60), (-80, -60), (-60, -60), (-40, -60), (-20, -60), (0, -60)]
    floor :: Platform
    floor = Platform { _platformObject = staticObject 200 10 0 0 }
    floatingPlatform :: Platform
    floatingPlatform = Platform { _platformObject = staticObject 200 10 (-100) 90 }
    verticalPlatform :: Platform
    verticalPlatform = Platform { _platformObject = staticObject 10 200 50 40 }

mkTile :: TileType -> Vector -> Tile
mkTile tiletype (x, y) = Tile { _tileType = tiletype
                              , _tileObject = staticObject tileSize tileSize x y }

spawnPlayer :: Player
spawnPlayer = Player { _playerObject = staticObject 20 20 20 300 & speedY .~ -100}

respawnPlayer :: PlayerCmds -> Player -> Player
respawnPlayer cmds player
  | cmds^.respawn = spawnPlayer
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

shootPlayer :: PlayerCmds -> Player -> World -> World
shootPlayer cmds player world
  | cmds^.shoot = world & projectiles %~ (makeProjectile (middle (player^.playerObject)) dir <|)
  | otherwise = world
  where
    dir :: Vector
    dir =  V.normalizeV (cmds^.aim._1 - player^.playerObject.posX, cmds^.aim._2 - player^.playerObject.posY)

makeProjectile :: Vector -> Vector -> Projectile
makeProjectile pos dir = Projectile { _projectileObject = movingObject 5 5 pos (V.mulSV 500 dir)
                                    , _age = 0 }

updateWorld :: Float -> World -> IO World
updateWorld time world = considerExit (destroyOutOfBounds (tickWorld (tickPlayer world)))
  where
    considerExit :: World -> IO World
    considerExit world
      | world^.commands.exit = exitSuccess
      | otherwise = return world
    updateWorldFromInput :: World -> World
    updateWorldFromInput world = shootPlayer (world^.commands) (world^.player) world
    updatePlayerFromInput :: PlayerCmds -> Player -> Player
    updatePlayerFromInput cmds = respawnPlayer cmds . walkPlayer cmds . jumpPlayer cmds
    updatedPlayer :: Player
    updatedPlayer = updatePlayerFromInput (world^.commands) (world^.player)
    staticObjects :: [Object]
    staticObjects = world^..platforms.traverse.platformObject ++ world^..tiles.traverse.tileObject
    tickPlayer :: World -> World
    tickPlayer world = world & player.playerObject .~ tick staticObjects (updatedPlayer^.playerObject) time
    tickWorld :: World -> World
    tickWorld world = tickProjectiles (updateWorldFromInput world)
    tickProjectiles :: World -> World
    tickProjectiles world = world & projectiles .~ (catMaybes (map (tickProjectile time) (world^.projectiles)))
    tickProjectile :: Time -> Projectile -> Maybe Projectile
    tickProjectile time p
      | p^.age > maxProjectileAge = Nothing
      | otherwise = Just $ p & projectileObject .~ tick staticObjects (p^.projectileObject) time
                             & age +~ time
    maxProjectileAge :: Float
    maxProjectileAge = 5.0
    expandedWorldBounds :: World -> (Int, Int)
    expandedWorldBounds world = let (height, width) = world^.mapSize in (3 * height, 3 * width)
    destroyOutOfBounds :: World -> World
    destroyOutOfBounds world = flip execState world $ do
      world <- get
      when (objectOutOfBounds (world^.player.playerObject) (world^.mapSize)) $
         player .= spawnPlayer
      let (mapHeight, mapWidth) = world^.mapSize
      projectiles %= filter (\p -> not (objectOutOfBounds (p^.projectileObject) (expandedWorldBounds world)))
    objectOutOfBounds :: Object -> (Int, Int) -> Bool
    objectOutOfBounds obj (w, h)
      | right obj < - fromIntegral w / 2 = True
      | left obj > fromIntegral w / 2 = True
      | top obj  < - fromIntegral h / 2 = True
      | bottom obj > fromIntegral h / 2 = True
      | otherwise = False
