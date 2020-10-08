{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module World
    ( PlayerCmds(PlayerCmds)
    , Tile
    , HasObject(..)
    , TileType(..)
    , HasTileType(..)
    , World
    , initWorld
    , updateWorld
    , player
    , platforms
    , tiles
    , images
    , paused
    , menu
    , mapSize
    , projectiles
    , commands
    , moveLeft
    , moveRight
    , fastExit
    , jump
    , aim
    , respawn
    , shoot
    , pause
    , unpause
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
import           Text.Printf
import           Vector

type Time = Float

newtype Player = Player { _object :: Object }
$(makeFieldsNoPrefix ''Player)

newtype Platform = Platform { _object :: Object }
$(makeFieldsNoPrefix ''Platform)

data Projectile = Projectile { _object :: Object
                             , _age    :: Time }
$(makeFieldsNoPrefix ''Projectile)

data TileType = Stone
              | Dirt
              deriving (Show, Enum)

data Tile = Tile { _tileType :: TileType
                 , _object   :: Object }
$(makeFieldsNoPrefix ''Tile)

data PlayerCmds = PlayerCmds { _moveLeft  :: Bool
                             , _moveRight :: Bool
                             , _jump      :: Bool
                             , _fastExit  :: Bool
                             , _pause     :: Bool
                             , _unpause   :: Bool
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
                   , _menu        :: Menu PauseMenuAction
                   , _images      :: IntMap.IntMap Gloss.Picture }
$(makeLenses ''World)

walkSpeed = 180 :: Float
jumpSpeed = 180 :: Float
tileSize = 20 :: Float

initWorld :: (Int, Int) -> World
initWorld mapSize = World { _paused = False
                          , _player = initPlayer
                          , _platforms = [] --platforms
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
                                , _unpause = False
                                , _respawn = False
                                , _shoot = False
                                , _aim = (0, 0) }
    initPlayer :: Player
    initPlayer = spawnPlayer
    platforms :: [Platform]
    platforms = [floor, floatingPlatform, verticalPlatform]
    tiles :: [Tile]
    tiles = floatingTiles ++ bottomTiles ++ leftTiles ++ rightTiles ++ dirtTiles
    mkTilePlatform :: Vector -> [Tile]
    mkTilePlatform (x, y) = map (mkTile Stone . (\i -> (x + i * 20, y))) [1..8]
    floatingTiles :: [Tile]
    floatingTiles = concat [ mkTilePlatform (-120, -200)
                           , mkTilePlatform (60, 0)
                           , mkTilePlatform (-120, 140)
                           , mkTilePlatform (-240, 200)
                           , mkTilePlatform (200, -100) ]
    floor :: Platform
    floor = Platform { _object = staticObject 200 10 0 0 }
    floatingPlatform :: Platform
    floatingPlatform = Platform { _object = staticObject 200 10 (-100) 90 }
    verticalPlatform :: Platform
    verticalPlatform = Platform { _object = staticObject 10 200 50 40 }
    bottomTiles :: [Tile]
    bottomTiles = [mkTile Stone (i * 20 - 400, -300) | i <- [0..40], i < 19 || i > 21]
    leftTiles :: [Tile]
    leftTiles = map (mkTile Stone . (\i -> (-400, i * 20 - 300))) [0..30]
    rightTiles :: [Tile]
    rightTiles = map (mkTile Stone . (\i -> (380, i * 20 - 300))) [0..30]
    mkDirtPyramid :: Vector -> [Tile]
    mkDirtPyramid (x, y) = do
      height <- [0..4]
      width <- [0..((4 - height) * 2)]
      return $ mkTile Dirt ((height + width) * 20 + x, height * 20 + y)
    dirtTiles :: [Tile]
    dirtTiles = mkDirtPyramid (-320, -280)

mkTile :: TileType -> Vector -> Tile
mkTile tiletype (x, y) = Tile { _tileType = tiletype
                              , _object = staticObject tileSize tileSize x y }

spawnPlayer :: Player
spawnPlayer = Player { _object = staticObject 20 20 20 300 & vel.vec.y .~ -100}

respawnPlayer :: PlayerCmds -> Player -> Player
respawnPlayer cmds player
  | cmds^.respawn = spawnPlayer
  | otherwise = player

jumpPlayer :: PlayerCmds -> Player -> Player
jumpPlayer cmds player
  | (cmds^.jump) && (player^.object.grounded) = player & object.vel.vec.y .~ jumpSpeed
  | otherwise = player

walkPlayer :: PlayerCmds -> Player -> Player
walkPlayer cmds = changeSpeed (getDirection cmds)
  where
    changeSpeed :: Direction -> Player -> Player
    changeSpeed Stay player      = player & object.vel.vec.x .~ 0
    changeSpeed MoveLeft player  = player & object.vel.vec.x .~ -walkSpeed
    changeSpeed MoveRight player = player & object.vel.vec.x .~ walkSpeed
    getDirection :: PlayerCmds -> Direction
    getDirection cmds
      | (cmds^.moveLeft) && not (cmds^.moveRight) = MoveLeft
      | not (cmds^.moveLeft) && (cmds^.moveRight) = MoveRight
      | otherwise = Stay

shootPlayer :: PlayerCmds -> Player -> World -> World
shootPlayer cmds player world
  | cmds^.shoot = world & projectiles %~ (makeProjectile (middle (player^.object)) dir <|)
  | otherwise = world
  where
    dir :: Vector
    dir =  normalize (cmds^.aim._1 - player^.object.rect.pos.vec.x
                     , cmds^.aim._2 - player^.object.rect.pos.vec.y)

makeProjectile :: Vector -> Vector -> Projectile
makeProjectile pos dir = Projectile { _object = movingObject 5 5 pos (V.mulSV 500 dir)
                                    , _age = 0 }

updateWorld :: Float -> World -> IO World
updateWorld time world
  | world^.paused = if world^.commands.unpause
                       then pauseWorld False world
                       else tickPaused world
  | otherwise = if world^.commands.pause
                   then pauseWorld True world
                   else considerExit (destroyOutOfBounds (tickWorld (tickPlayer world)))
  where
    tickPaused :: World -> IO World
    tickPaused world = do
      world <- processMenuSelection (world^.menu.selection) world
      return $ world & menu.selection .~ Nothing
    pauseWorld :: Bool -> World -> IO World
    pauseWorld doPause world
      | doPause = do
        putStrLn "Paused"
        return $ world & paused .~ True
                       & commands.pause .~ False
      | otherwise = do
        putStrLn "Resumed"
        return $ world & paused .~ False
                       & commands.unpause .~ False
    processMenuSelection :: Maybe PauseMenuAction -> World -> IO World
    processMenuSelection (Just Continue) world = pauseWorld False world
    processMenuSelection (Just Exit) world     = exitSuccess
    processMenuSelection Nothing world         = return world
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
    staticObjects = world^..platforms.traverse.object ++ world^..tiles.traverse.object
    tickPlayer :: World -> World
    tickPlayer world = world & player.object .~ tick staticObjects (updatedPlayer^.object) time
    tickWorld :: World -> World
    tickWorld world = tickProjectiles (updateWorldFromInput world)
    tickProjectiles :: World -> World
    tickProjectiles world = world & projectiles .~ mapMaybe (tickProjectile time) (world^.projectiles)
    tickProjectile :: Time -> Projectile -> Maybe Projectile
    tickProjectile time p
      | p^.age > maxProjectileAge = Nothing
      | otherwise = Just $ p & object .~ tick staticObjects (p^.object) time
                             & age +~ time
    maxProjectileAge :: Float
    maxProjectileAge = 5.0
    expandedWorldBounds :: World -> (Int, Int)
    expandedWorldBounds world = let (height, width) = world^.mapSize in (3 * height, 3 * width)
    destroyOutOfBounds :: World -> World
    destroyOutOfBounds world = flip execState world $ do
      world <- get
      when (objectOutOfBounds (world^.player.object) (expandedWorldBounds world)) $
         player .= spawnPlayer
      let (mapHeight, mapWidth) = world^.mapSize
      projectiles %= filter (\p -> not (objectOutOfBounds (p^.object) (expandedWorldBounds world)))
    objectOutOfBounds :: Object -> (Int, Int) -> Bool
    objectOutOfBounds obj (w, h)
      | right obj < - fromIntegral w / 2 = True
      | left obj > fromIntegral w / 2 = True
      | top obj  < - fromIntegral h / 2 = True
      | bottom obj > fromIntegral h / 2 = True
      | otherwise = False
