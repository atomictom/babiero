{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances     #-}

module GameLoop (
  updateWorld
  ) where


import           Control.Lens
import           Control.Monad
import           Control.Monad.State.Strict
import           Data.Maybe                 (mapMaybe)
import           Geometry
import           Input
import           Menu
import           Object
import           Player
import           Projectile
import           System.Exit                (exitSuccess)
import           Vector
import           World

type Time = Float

shootPlayer :: Input -> Player -> World -> World
shootPlayer cmds player world
  | cmds^.shoot = world & projectiles %~ (mkProjectile (middle (player^.object)) dir <|)
  | otherwise = world
  where
    dir :: Vector
    dir =  normalize (cmds^.aim._1 - player^.object.rect.pos.vec.x
                     , cmds^.aim._2 - player^.object.rect.pos.vec.y)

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
    updatePlayerFromInput :: Input -> Player -> Player
    updatePlayerFromInput cmds = respawnPlayer cmds . walkPlayer cmds . jumpPlayer cmds
    updatedPlayer :: World -> Player
    updatedPlayer world = updatePlayerFromInput (world^.commands) (world^.player)
    staticObjects :: [Object]
    staticObjects = world^..tiles.traverse.object
    tickPlayer :: World -> World
    tickPlayer world = let (obj', maybeCollision) = tick staticObjects (updatedPlayer world^.object) time
                       in world & player.object .~  obj'
                                & player.grounded .~ (maybeCollision^?_Just.side == Just Top)
    tickWorld :: World -> World
    tickWorld world = tickProjectiles (updateWorldFromInput world)
    tickProjectiles :: World -> World
    tickProjectiles world = world & projectiles .~ mapMaybe (tickProjectile time) (world^.projectiles)
    tickProjectile :: Time -> Projectile -> Maybe Projectile
    tickProjectile time p
      | p^.age > maxProjectileAge = Nothing
      | otherwise = let (obj', maybeCollision) = tick staticObjects (p^.object) time
                        in case maybeCollision of
                                Just _ -> Nothing
                                Nothing -> Just $ p & object .~ obj'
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
