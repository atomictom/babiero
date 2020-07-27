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

data Shape = Shape { _width  :: Float
                   , _height :: Float
                   , _posX   :: Float
                   , _posY   :: Float }
$(makeLenses ''Shape)

top :: Shape -> Float
top shape = shape^.posY + (shape^.height / 2)

bottom :: Shape -> Float
bottom shape = shape^.posY - (shape^.height / 2)

collided :: Shape -> Shape -> Bool
collided s1 s2 = bottom s1 - top s2 < 1
