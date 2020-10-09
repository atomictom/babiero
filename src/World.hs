{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module World
    ( World
    , initWorld
    , player
    , tiles
    , images
    , paused
    , menu
    , mapSize
    , projectiles
    , commands
    , aim
    ) where

import           Control.Lens
import qualified Data.IntMap.Strict as IntMap
import           Geometry
import qualified Graphics.Gloss     as Gloss
import           Input
import           Menu
import           Object
import           Player
import           Projectile
import           System.Exit        (exitSuccess)
import           Text.Printf
import           Tile
import           Vector

type Time = Float


data World = World { _paused      :: Bool
                   , _player      :: Player
                   , _tiles       :: [Tile]
                   , _commands    :: Input
                   , _mapSize     :: (Int, Int)
                   , _projectiles :: [Projectile]
                   , _menu        :: Menu PauseMenuAction
                   , _images      :: IntMap.IntMap Gloss.Picture }
$(makeLenses ''World)


initWorld :: (Int, Int) -> World
initWorld mapSize = World { _paused = False
                          , _player = initPlayer
                          , _tiles = tiles
                          , _commands = initInput
                          , _mapSize = mapSize
                          , _projectiles = []
                          , _menu = pauseMenu
                          , _images = IntMap.empty }
  where
    initPlayer :: Player
    initPlayer = spawnPlayer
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
