{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE TupleSections         #-}

module GameLoop (
  updateWorld
  ) where


import           Control.Lens
import           Control.Monad
import           Control.Monad.State.Strict
import           Data.List                  (foldl')
import           Data.Maybe                 (isNothing, mapMaybe, maybe)
import           Geometry
import           Input
import           Menu
import           Object
import           Player
import           Projectile
import           System.Exit                (exitSuccess)
import           Tile
import           Vector
import           World

type Time = Float

shootPlayer :: Input -> Player -> World -> World
shootPlayer cmds player world
  | cmds^.shoot = world & projectiles %~ (mkProjectile (middle (player^.object)) dir <|)
  | otherwise = world
  where
    dir :: Vector
    dir =  normalize $ sub (cmds^.aim) (player^.object.rect.pos)

expandedWorldBounds :: World -> (Int, Int)
expandedWorldBounds world = let (height, width) = world^.mapSize
                                in (3 * height, 3 * width)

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

tickPaused :: World -> IO World
tickPaused world = do
  world <- processMenuSelection (world^.menu.selection) world
  return $ world & menu.selection .~ Nothing
  where
    processMenuSelection :: Maybe PauseMenuAction -> World -> IO World
    processMenuSelection (Just Continue) world = pauseWorld False world
    processMenuSelection (Just Exit) world     = exitSuccess
    processMenuSelection Nothing world         = return world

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

staticObjects :: World -> [Object]
staticObjects world = world^..tiles.traverse.object

tickPlayer :: Time -> World -> World
tickPlayer time world = let (obj', maybeCollision) = tick (staticObjects world) (updatedPlayer world^.object) time
                   in world & player.object .~  obj'
                            & player.grounded .~ (maybeCollision^?_Just.side == Just Top)

tickWorld :: Time -> World -> World
tickWorld time world = tickProjectiles time (updateWorldFromInput world)

tickProjectiles :: Time -> World -> World
tickProjectiles time world = world & projectiles .~ filter (\p -> not $ p^.destroy) updatedProjectiles
                                   & tiles .~ updatedTiles
  where
    (updatedProjectiles, updatedTiles) = flip runState (world^.tiles) $ mapM (tickProjectile time) (world^.projectiles)

tickProjectile :: Time -> Projectile -> State [Tile] Projectile
tickProjectile time proj
  | proj^.age > maxProjectileAge = return $ proj & destroy .~ True
  | otherwise = do
    tiles <- get
    let (tiles', maybeProj) = projectileCollision tiles proj time
    put tiles'
    case maybeProj of
         Nothing    -> return $ proj & destroy .~ True
         Just proj' -> return $ proj' & age +~ time

projectileCollision :: [Tile] -> Projectile -> Time -> ([Tile], Maybe Projectile)
projectileCollision tiles projectile time = (updatedTiles, updatedProjectile)
  where
    updatedTiles :: [Tile]
    updatedTiles = filter tileAlive updatedTileHealth
    tileAlive :: Tile -> Bool
    tileAlive tile = case tile^.health of
                          Just h  -> h > 0
                          Nothing -> True
    updatedTileHealth :: [Tile]
    updatedTileHealth = case projectileClosestCollision of
                       Nothing -> tiles
                       Just (i, _) -> tiles & ix i.health._Just -~ (projectile^.damage)
    updatedProjectile :: Maybe Projectile
    updatedProjectile = do
      obj' <- updatePosition (updateSpeed (applyGravity (projectile^.object) time) time) time
      return $ projectile & object .~ obj'
    updatePosition :: Object -> Time -> Maybe Object
    updatePosition obj time =
      case projectileClosestCollision of
           Nothing -> Just $ moveObject obj time
           Just _  -> Nothing
    allCollisions :: [Maybe (Int, Collision)]
    allCollisions =  indexMaybe $ map (timeIntervalCollision (projectile^.object) time) (tiles^..each.object)
    indexMaybe :: [Maybe Collision] -> [Maybe (Int, Collision)]
    indexMaybe = zipWith (\i m -> (i, ) <$> m) [0..]
    projectileClosestCollision :: Maybe (Int, Collision)
    projectileClosestCollision = foldl' closestCollision Nothing allCollisions
    closestCollision :: Maybe (Int, Collision) -> Maybe (Int, Collision) -> Maybe (Int, Collision)
    closestCollision Nothing x = x
    closestCollision x Nothing = x
    closestCollision (Just (i1, c1)) (Just (i2, c2))
      | c1^.fractionMoved <= c2^.fractionMoved = Just (i1, c1)
      | otherwise = Just (i2, c2)

updateWorld :: Float -> World -> IO World
updateWorld time world
  | world^.paused = if world^.commands.unpause
                       then pauseWorld False world
                       else tickPaused world
  | otherwise = if world^.commands.pause
                   then pauseWorld True world
                   else considerExit (destroyOutOfBounds (tickWorld time (tickPlayer time world)))
