module Main where

import           Control.Lens
import           Control.Monad                    (mapM)
import qualified Data.IntMap.Strict               as IntMap
import           Draw                             (drawWorld)
import           GameLoop                         (updateWorld)
import qualified Graphics.Gloss                   as Gloss
import qualified Graphics.Gloss.Interface.IO.Game as Game
import           Graphics.Gloss.Juicy             (loadJuicyPNG)
import           Process                          (processInput)
import           Tile                             (TileType (..))
import           World                            (images, initWorld)

sprites :: [(TileType, FilePath)]
sprites = [ (Stone, "assets/castleCenter.png")
          , (Dirt, "assets/grassCenter.png") ]

readPng :: FilePath -> IO Gloss.Picture
readPng path = do
  -- TODO: Use like a pink square or something if we can't load the image
  (Just img) <- loadJuicyPNG path
  return img

loadPictures :: IO (IntMap.IntMap Gloss.Picture)
loadPictures = IntMap.fromList <$> mapM loadPicture sprites
  where
    loadPicture :: (TileType, FilePath) -> IO (Int, Gloss.Picture)
    loadPicture (tiletype, path) = do
      pic <- readPng path
      return (fromEnum tiletype, pic)

main :: IO ()
main = do
  pictures <- loadPictures
  let world = initWorld mapSize & images .~ pictures
  Game.playIO display bgColor ups world drawWorld processInput updateWorld
  where
    mapSize = (800, 600)
    display = Gloss.InWindow "I am game" mapSize (10, 10)
    bgColor = Gloss.white
    ups = 60
