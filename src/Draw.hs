module Draw (drawWorld) where

import           Control.Lens
import qualified Data.IntMap.Strict        as IntMap
import qualified Graphics.Gloss            as Gloss
import qualified Graphics.Gloss.Data.Color as Color
import           Object
import           World

type Vector = (Float, Float)

translateFromWorldSpace :: Object -> Gloss.Picture -> Gloss.Picture
translateFromWorldSpace obj = Gloss.Translate x y
  where
    x = obj^.posX + (obj^.width / 2)
    y = obj^.posY + (obj^.height / 2)

drawPlayer :: Object -> Gloss.Picture
drawPlayer obj = translateFromWorldSpace obj (avatar (obj^.height))
  where
    avatar :: Float -> Gloss.Picture
    avatar height = Gloss.Circle (height / 2)

drawPlatform :: Object -> Gloss.Picture
drawPlatform obj = translateFromWorldSpace obj platform
  where
    platform = Gloss.rectangleSolid (obj^.width) (obj^.height)

drawTile :: (IntMap.IntMap Gloss.Picture) -> Tile -> Gloss.Picture
drawTile images tile = translateFromWorldSpace (tile^.tileObject) img
  where
    img = Gloss.Scale 0.286 0.286 $ images IntMap.! fromEnum (tile^.tileType)

drawAim :: Object -> Vector -> Gloss.Picture
drawAim p v = Gloss.line [middle p, v]

drawProjectile :: Object -> Gloss.Picture
drawProjectile obj = translateFromWorldSpace obj projectile
  where
    projectile = Gloss.circleSolid (obj^.height)

drawWorld :: World -> IO Gloss.Picture
drawWorld world = return $ Gloss.pictures $ drawProjectiles ++ drawPlatforms ++ drawTiles ++ [aimPicture, playerPicture]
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
