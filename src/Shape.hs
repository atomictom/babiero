module Shape
    ( Shape(Shape)
    , top
    , bottom
    , posX
    , posY
    , width
    , height
    ) where

data Shape = Shape { posX   :: Float
                   , posY   :: Float
                   , width  :: Float
                   , height :: Float }
top :: Shape -> Float
top shape = posY shape + (height shape / 2)

bottom :: Shape -> Float
bottom shape = posY shape - (height shape / 2)

