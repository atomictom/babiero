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
    , paused
    , menu
    , mapSize
    , projectiles
    , projectileObject
    , commands
    , moveLeft
    , moveRight
    , fastExit
    , jump
    , aim
    , respawn
    , shoot
    , pause
    ) where

import           Control.Lens
import           Control.Monad
import           Control.Monad.State.Strict
import qualified Data.IntMap.Strict         as IntMap
import           Data.Maybe                 (mapMaybe)
import           Geometry
import qualified Graphics.Gloss             as Gloss
import qualified Graphics.Gloss.Data.Vector as V
import           Menu
import           Object
import           System.Exit                (exitSuccess)
import           Vector

type Time = Float

newtype Player = Player { _playerObject :: Object }
$(makeLenses ''Player)

newtype Platform = Platform { _platformObject :: Object }
$(makeLenses ''Platform)

data Projectile = Projectile { _projectileObject :: Object
                             , _age              :: Time }
$(makeLenses ''Projectile)

data TileType = Stone
              | Dirt
              deriving (Show, Enum)

data Tile = Tile { _tileType   :: TileType
                 , _tileObject :: Object }
$(makeLenses ''Tile)

data PlayerCmds = PlayerCmds { _moveLeft  :: Bool
                             , _moveRight :: Bool
                             , _jump      :: Bool
                             , _fastExit  :: Bool
                             , _pause     :: Bool
                             , _aim       :: Vector
                             , _respawn   :: Bool
                             , _shoot     :: Bool }
                             deriving (Show)
$(makeLenses ''PlayerCmds)

data Direction = MoveLeft | MoveRight | Stay

data World = World { _paused      :: Bool
                   , _player      :: Player
                   , _platforms   :: [Platform]
                   , _tiles       :: [Tile]
                   , _commands    :: PlayerCmds
                   , _mapSize     :: (Int, Int)
                   , _projectiles :: [Projectile]
                   , _menu        :: Menu PauseMenu
                   , _images      :: IntMap.IntMap Gloss.Picture }
$(makeLenses ''World)

walkSpeed = 180 :: Float
jumpSpeed = 180 :: Float
tileSize = 20 :: Float

initWorld :: (Int, Int) -> World
initWorld mapSize = World { _paused = False
                          , _player = initPlayer
                          , _platforms = platforms
                          , _tiles = tiles
                          , _commands = initInputState
                          , _mapSize = mapSize
                          , _projectiles = []
                          , _menu = pauseMenu
                          , _images = IntMap.empty }
  where
    initInputState :: PlayerCmds
    initInputState = PlayerCmds { _moveLeft = False
                                , _moveRight = False
                                , _jump = False
                                , _fastExit = False
                                , _pause = False
                                , _respawn = False
                                , _shoot = False
                                , _aim = (0, 0) }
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
spawnPlayer = Player { _playerObject = staticObject 20 20 20 300 & vel.vec.y .~ -100}

respawnPlayer :: PlayerCmds -> Player -> Player
respawnPlayer cmds player
  | cmds^.respawn = spawnPlayer
  | otherwise = player

jumpPlayer :: PlayerCmds -> Player -> Player
jumpPlayer cmds player
  | (cmds^.jump) && (player^.playerObject.grounded) = player & playerObject.vel.vec.y .~ jumpSpeed
  | otherwise = player

walkPlayer :: PlayerCmds -> Player -> Player
walkPlayer cmds = changeSpeed (getDirection cmds)
  where
    changeSpeed :: Direction -> Player -> Player
    changeSpeed Stay player      = player & playerObject.vel.vec.x .~ 0
    changeSpeed MoveLeft player  = player & playerObject.vel.vec.x .~ -walkSpeed
    changeSpeed MoveRight player = player & playerObject.vel.vec.x .~ walkSpeed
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
    dir =  normalize (cmds^.aim._1 - player^.playerObject.rect.pos.vec.x
                     , cmds^.aim._2 - player^.playerObject.rect.pos.vec.y)

makeProjectile :: Vector -> Vector -> Projectile
makeProjectile pos dir = Projectile { _projectileObject = movingObject 5 5 pos (V.mulSV 500 dir)
                                    , _age = 0 }

updateWorld :: Float -> World -> IO World
updateWorld time world
  | world^.paused = tickPaused world
  | otherwise = if world^.commands.pause
                   then putStrLn "pause" >> return (world & paused .~ True)
                   else considerExit (destroyOutOfBounds (tickWorld (tickPlayer world)))
  where
    tickPaused :: World -> IO World
    tickPaused world = return world
    considerExit :: World -> IO World
    considerExit world
      | world^.commands.fastExit = exitSuccess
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
    tickProjectiles world = world & projectiles .~ mapMaybe (tickProjectile time) (world^.projectiles)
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
