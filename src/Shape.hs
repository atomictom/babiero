{-# LANGUAGE TemplateHaskell #-}

module Shape
    ( Shape(Shape)
    , _posX
    , _posY
    , _width
    , _height
    , posX
    , posY
    , width
    , height
    , collided
    ) where

import           Control.Lens
import           Graphics.Gloss.Geometry.Line

data Shape = Shape { _width  :: Float
                   , _height :: Float
                   , _posX   :: Float
                   , _posY   :: Float }
$(makeLenses ''Shape)

type Point = (Float, Float)

top :: Shape -> Float
top shape = shape^.posY + (shape^.height / 2)

right :: Shape -> Float
right shape = shape^.posX + (shape^.width / 2)

topRight :: Shape -> Point
topRight shape = (right shape, top shape)

bottom :: Shape -> Float
bottom shape = shape^.posY - (shape^.height / 2)

left :: Shape -> Float
left shape = shape^.posX - (shape^.width / 2)

bottomLeft :: Shape -> Point
bottomLeft shape = (left shape, bottom shape)

collided :: Shape -> Shape -> Bool
collided s1 s2 = not $ segClearsBox (bottomLeft s1) (topRight s1) (bottomLeft s2) (topRight s2)
