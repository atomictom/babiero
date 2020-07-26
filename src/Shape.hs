module Shape
    ( Shape(Shape)
    , posX
    , posY
    , width
    , height
    , collided
    ) where

data Shape = Shape { width  :: Float
                   , height :: Float
                   , posX   :: Float
                   , posY   :: Float }

top :: Shape -> Float
top shape = posY shape + (height shape / 2)

bottom :: Shape -> Float
bottom shape = posY shape - (height shape / 2)

collided :: Shape -> Shape -> Bool
collided s1 s2 = bottom s1 - top s2 < 1
