{-# LANGUAGE RankNTypes      #-}
{-# LANGUAGE TemplateHaskell #-}

module Object
    ( Object(Object)
    , _posX
    , _posY
    , _width
    , _height
    , _speedX
    , _speedY
    , _accX
    , _accY
    , posX
    , posY
    , speedX
    , speedY
    , accX
    , accY
    , width
    , height
    , aabbCollision
    ) where

import           Control.Lens
import           Data.List                    (foldl')
import           Graphics.Gloss.Data.Vector   (magV)
import           Graphics.Gloss.Geometry.Line

type Vector = (Float, Float)
type Time = Float
type Segment = (Vector, Vector)

-- The origin of an object is the top left corner (that is, the _posX is the
-- left side of the object and the _posY is the top of the object).
data Object = Object { _width  :: Float
                     , _height :: Float
                     , _posX   :: Float
                     , _posY   :: Float
                     , _speedX :: Float
                     , _speedY :: Float
                     , _accX   :: Float
                     , _accY   :: Float
                     , _static :: Bool }
            deriving (Show, Eq)
$(makeLenses ''Object)

data Side = Top | Bottom | LeftSide | RightSide
          deriving (Show, Eq)
data Collision = Collision { _side :: Side , _vector :: Vector }
               deriving (Show, Eq)
$(makeLenses ''Collision)

gravity :: Float
gravity = 240

tick :: [Object] -> Object -> Time -> Object
tick statics dynamic time = updatePosition (updateSpeed (applyGravity dynamic time) time) time
  where
    updateSpeed :: Object -> Time -> Object
    updateSpeed obj time = obj
                         & speedX +~ ((obj^.accX) * time)
                         & speedY +~ (obj^.accY * time)
    updatePosition :: Object -> Time -> Object
    updatePosition obj time =
      case dynamicClosestCollision statics dynamic time of
           Nothing -> obj & posX +~ (obj^.speedX * time)
                          & posY +~ (obj^.speedY * time)
           Just c -> let (newX, newY) = adjustForSide obj c in obj
                                                               & posX .~ newX
                                                               & posY .~ newY
                                                               & speedLensForSide (c^.side) .~ 0
    allCollisions :: [Maybe Collision]
    allCollisions = map (collision dynamic time) statics
    dynamicClosestCollision :: [Object] -> Object -> Time -> Maybe Collision
    dynamicClosestCollision statics dynamic time = foldl' (closestCollision dynamic) Nothing allCollisions
    adjustForSide :: Object -> Collision -> Vector
    adjustForSide obj c
      | c^.side == Bottom || c^.side == RightSide = c^.vector
      | c^.side == Top = let (x, y) = c^.vector in (x, y - obj^.height)
      | c^.side == LeftSide = let (x, y) = c^.vector in (x - obj^.width, y)
    speedLensForSide :: Side -> Lens' Object Float
    speedLensForSide Top       = speedY
    speedLensForSide Bottom    = speedY
    speedLensForSide LeftSide  = speedX
    speedLensForSide RightSide = speedX
    applyGravity :: Object -> Time -> Object
    applyGravity obj time = obj & accY +~ (gravity * time)

position :: Object -> Vector
position obj = (obj^.posX, obj^.posY)

nextPosition :: Object -> Time -> Vector
nextPosition obj time = (obj^.posX + (obj^.speedX * time), obj^.posY + (obj^.speedY * time))

moveSegment :: Object -> Time -> Segment
moveSegment obj time = (position obj, nextPosition obj time)

vectorDiff :: Vector -> Vector -> Vector
vectorDiff (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)

data Quadrant = TopLeft | BottomLeft | TopRight | BottomRight
quadrant :: Object -> Object -> Quadrant
quadrant dynamic static
  | dynamic^.posY <= static^.posY && dynamic^.posX <= static^.posX = TopLeft
  | dynamic^.posY > static^.posY && dynamic^.posX <= static^.posX = BottomLeft
  | dynamic^.posY <= static^.posY && dynamic^.posX > static^.posX = TopRight
  | otherwise = BottomRight

-- Finds if a dynamic object and a static object will have collided after some
-- given time step. Returns Nothing if there will be no collision.
collision :: Object -> Time -> Object -> Maybe Collision
collision dynamic time static = case quadrant dynamic static of
                                           TopLeft -> closestCollision dynamic topIntersect leftIntersect
                                           BottomLeft -> closestCollision dynamic bottomIntersect leftIntersect
                                           TopRight -> closestCollision dynamic topIntersect rightIntersect
                                           BottomRight -> closestCollision dynamic bottomIntersect rightIntersect
  where
    dynamicSegment :: Segment
    dynamicSegment = moveSegment dynamic time
    topSegment :: Segment
    topSegment = (topLeft static, topRight static)
    bottomSegment :: Segment
    bottomSegment = (bottomLeft static, bottomRight static)
    leftSegment :: Segment
    leftSegment = (topLeft static, bottomLeft static)
    rightSegment :: Segment
    rightSegment = (topRight static, bottomRight static)
    topIntersect :: Maybe Collision
    topIntersect = Collision Top <$> intersectSegments dynamicSegment topSegment
    bottomIntersect :: Maybe Collision
    bottomIntersect = Collision Bottom <$> intersectSegments dynamicSegment bottomSegment
    leftIntersect :: Maybe Collision
    leftIntersect = Collision LeftSide <$> intersectSegments dynamicSegment leftSegment
    rightIntersect :: Maybe Collision
    rightIntersect = Collision RightSide <$> intersectSegments dynamicSegment rightSegment

intersectSegments :: Segment -> Segment -> Maybe Vector
intersectSegments (p1, p2) (p3, p4) = intersectSegSeg p1 p2 p3 p4

-- Picks the collision which is closest to the given object
closestCollision :: Object -> Maybe Collision -> Maybe Collision -> Maybe Collision
closestCollision _ Nothing x = x
closestCollision _ x Nothing = x
closestCollision obj (Just c1) (Just c2)
  | distanceFromObj (c1^.vector) <= distanceFromObj (c2^.vector) = Just c1
  | otherwise = Just c2
  where
    distanceFromObj :: Vector -> Vector
    distanceFromObj = vectorDiff (position obj)


top :: Object -> Float
top obj = obj^.posY

left :: Object -> Float
left obj = obj^.posX

bottom :: Object -> Float
bottom obj = obj^.posY + obj^.height

right :: Object -> Float
right obj = obj^.posX + obj^.width

topRight :: Object -> Vector
topRight obj = (right obj, top obj)

topLeft :: Object -> Vector
topLeft obj = (left obj, top obj)

bottomRight :: Object -> Vector
bottomRight obj = (right obj, bottom obj)

bottomLeft :: Object -> Vector
bottomLeft obj = (left obj, bottom obj)

aabbCollision :: Object -> Object -> Bool
aabbCollision o1 o2 = not $ segClearsBox (bottomLeft o1) (topRight o1) (bottomLeft o2) (topRight o2)
