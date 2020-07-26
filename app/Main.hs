module Main where

import           Draw
import qualified Graphics.Gloss as Gloss
import           Input
import           Shape
import           World

main :: IO ()
main = Gloss.play display bgColor ups initWorld drawWorld handleInput updateWorld
  where
    display = Gloss.InWindow "I am game" (800, 600) (10, 10)
    bgColor = Gloss.white
    ups = 60
