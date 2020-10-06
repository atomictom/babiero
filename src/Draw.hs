module Draw (drawWorld) where

import           Control.Lens
import qualified Data.IntMap.Strict        as IntMap
import           Geometry
import qualified Graphics.Gloss            as Gloss
import qualified Graphics.Gloss.Data.Color as Color
import           Menu
import           Object
import           Vector
import           World

translateFromWorldSpace :: Object -> Gloss.Picture -> Gloss.Picture
translateFromWorldSpace obj = Gloss.translate x' y'
  where
    x' = obj^.rect.pos.vec.x + (obj^.rect.width / 2)
    y' = obj^.rect.pos.vec.y + (obj^.rect.height / 2)

drawPlayer :: Object -> Gloss.Picture
drawPlayer obj = translateFromWorldSpace obj (avatar (obj^.rect.height))
  where
    avatar :: Float -> Gloss.Picture
    avatar height = Gloss.Circle (height / 2)

drawPlatform :: Object -> Gloss.Picture
drawPlatform obj = translateFromWorldSpace obj platform
  where
    platform = Gloss.rectangleSolid (obj^.rect.width) (obj^.rect.height)

drawTile :: IntMap.IntMap Gloss.Picture -> Tile -> Gloss.Picture
drawTile images tile = translateFromWorldSpace (tile^.tileObject) img
  where
    img = Gloss.Scale 0.286 0.286 $ images IntMap.! fromEnum (tile^.tileType)

drawAim :: Object -> Vector -> Gloss.Picture
drawAim p v = Gloss.line [middle p, v]

drawProjectile :: Object -> Gloss.Picture
drawProjectile obj = translateFromWorldSpace obj projectile
  where
    projectile = Gloss.circleSolid (obj^.rect.height)

drawMenu :: World -> IO Gloss.Picture
drawMenu world = return $ Gloss.pictures [drawButtons (world^.mapSize) (world^.menu)]
  where
    drawBackground :: Gloss.Picture
    drawBackground = let (width, height) = world^.mapSize in
                     Gloss.color Color.magenta (Gloss.rectangleSolid (fromIntegral width) (fromIntegral height))
    drawTitle :: Gloss.Picture
    drawTitle = Gloss.text (world^.menu.title)
    drawButton :: (Show a, Enum a, Bounded a) => (Int, Int) -> Menu a -> a -> Gloss.Picture
    drawButton size menu item = let rect = buttonPosition size menu item
                                    red = Gloss.color Color.red
                                    button = Gloss.rectangleSolid (rect^.menuWidth) (rect^.menuHeight)
                                    -- button = Gloss.rectangleSolid 200 200
                                    text = Gloss.text (show item)
                                    -- translate = uncurry Gloss.translate (rect^.pos)
                                    translate = id
                                    in
                                    translate $ Gloss.Pictures [red button, text]
    drawButtons :: (Show a, Enum a, Bounded a) => (Int, Int) -> Menu a -> Gloss.Picture
    drawButtons size menu = Gloss.Pictures $ map (drawButton size menu) (menu^.menuItems)

drawScene :: World -> IO Gloss.Picture
drawScene world = return $ Gloss.pictures $ drawProjectiles ++ drawPlatforms ++ drawTiles ++ [aimPicture, playerPicture]
  where
    drawPlatforms :: [Gloss.Picture]
    drawPlatforms = map (drawPlatform . view platformObject) (world^.platforms)
    drawTiles :: [Gloss.Picture]
    drawTiles = map (drawTile (world^.images)) (world^.tiles)
    playerPicture :: Gloss.Picture
    playerPicture = drawPlayer (world^.player.playerObject)
    aimPicture :: Gloss.Picture
    aimPicture = drawAim (world^.player.playerObject) (world^.commands.aim)
    drawProjectiles :: [Gloss.Picture]
    drawProjectiles = map (drawProjectile . view projectileObject) (world^.projectiles)

drawWorld :: World -> IO Gloss.Picture
drawWorld world = if world^.paused
                     then drawMenu world
                     else drawScene world
