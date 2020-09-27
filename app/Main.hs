module Main where

import           Draw
import qualified Graphics.Gloss                   as Gloss
import qualified Graphics.Gloss.Interface.IO.Game as Game
import           Input
import           World

main :: IO ()
main = Game.playIO display bgColor ups (initWorld mapSize) drawWorld handleInput updateWorld
  where
    mapSize = (800, 600)
    display = Gloss.InWindow "I am game" mapSize (10, 10)
    bgColor = Gloss.white
    ups = 60
