{-# LANGUAGE ApplicativeDo   #-}
{-# LANGUAGE RankNTypes      #-}
{-# LANGUAGE TemplateHaskell #-}

module Object
    ( Object(Object)
    , _posX
    , _posY
    , _width
    , _height
    , staticObject
    , movingObject
    , width
    , height
    , posX
    , posY
    , speedX
    , speedY
    , accX
    , accY
    , grounded
    , aabbCollision
    , tick
    , middle
    , top
    , bottom
    , left
    , right
    ) where

import           Control.Lens
import           Data.List                    (foldl')
import           Graphics.Gloss.Data.Vector   (magV)
import           Graphics.Gloss.Geometry.Line
import           System.IO.Unsafe             (unsafePerformIO)

unsafePrint :: Show a => a -> a
unsafePrint a = seq (unsafePerformIO (print a)) a

type Vector = (Float, Float)
type Time = Float
type Segment = (Vector, Vector)

-- The origin of an object is the top left corner (that is, the _posX is the
-- left side of the object and the _posY is the top of the object).
data Object = Object { _width    :: Float
                     , _height   :: Float
                     , _posX     :: Float
                     , _posY     :: Float
                     , _speedX   :: Float
                     , _speedY   :: Float
                     , _accX     :: Float
                     , _accY     :: Float
                     , _grounded :: Bool }
            deriving (Show, Eq)
$(makeLenses ''Object)

data Side = Top | Bottom | LeftSide | RightSide
          deriving (Show, Eq)
data Collision = Collision { _side   :: Side
                           -- vector is the position of the object just before collision
                           , _vector :: Vector }
               deriving (Show, Eq)
$(makeLenses ''Collision)

gravity :: Float
gravity = -240

staticObject :: Float -> Float -> Float -> Float -> Object
staticObject width height x y = Object { _width = width
                                       , _height = height
                                       , _posX = x
                                       , _posY = y
                                       , _speedX = 0
                                       , _speedY = 0
                                       , _accX = 0
                                       , _accY = 0
                                       , _grounded = False }

movingObject :: Float -> Float -> Vector -> Vector -> Object
movingObject width height pos vel = Object { _width = width
                                           , _height = height
                                           , _posX = fst pos
                                           , _posY = snd pos
                                           , _speedX = fst vel
                                           , _speedY = snd vel
                                           , _accX = 0
                                           , _accY = 0
                                           , _grounded = False }

tick :: [Object] -> Object -> Time -> Object
tick statics dynamic time = updatePosition (updateSpeed (applyGravity dynamic time) time) time
  where
    updatePosition :: Object -> Time -> Object
    updatePosition obj time =
      case dynamicClosestCollision statics dynamic time of
           Nothing -> moveObject obj time & grounded .~ False
           Just c -> let (newX, newY) = adjustForSide obj c
                     in obj & posX .~ newX
                            & posY .~ newY
                            & speedLensForSide (c^.side) .~ 0
                            & accLensForSide (c^.side) .~ 0
                            & grounded .~ (c^.side == Top)
    allCollisions :: [Maybe Collision]
    allCollisions = map (aabbCollision dynamic 0) statics ++ map (aabbCollision dynamic time) statics
    dynamicClosestCollision :: [Object] -> Object -> Time -> Maybe Collision
    dynamicClosestCollision statics dynamic time = foldl' (closestCollision dynamic) Nothing allCollisions
    adjustForSide :: Object -> Collision -> Vector
    adjustForSide obj c
      | c^.side == Bottom = let (x, y) = c^.vector in (x, y - heightAdjust - epsilon)
      | c^.side == LeftSide = let (x, y) = c^.vector in (x - widthAdjust - epsilon, y)
      | c^.side == Top = let (x, y) = c^.vector in (x, y + epsilon)
      | c^.side == RightSide = let (x, y) = c^.vector in (x + epsilon, y)
    -- Necessary for the vector based collision algorithm.
    heightAdjust :: Float
    heightAdjust = 0
    widthAdjust :: Float
    widthAdjust = 0
    epsilon :: Float
    epsilon = 0.1
    speedLensForSide :: Side -> Lens' Object Float
    speedLensForSide Top       = speedY
    speedLensForSide Bottom    = speedY
    speedLensForSide LeftSide  = speedX
    speedLensForSide RightSide = speedX
    accLensForSide :: Side -> Lens' Object Float
    accLensForSide Top       = accY
    accLensForSide Bottom    = accY
    accLensForSide LeftSide  = accX
    accLensForSide RightSide = accX
    updateSpeed :: Object -> Time -> Object
    updateSpeed obj time = obj
                         & speedX +~ (obj^.accX * time)
                         & speedY +~ (obj^.accY * time)
    applyGravity :: Object -> Time -> Object
    applyGravity obj time = obj & accY +~ (gravity * time)


moveObject :: Object -> Time -> Object
moveObject obj time = let (offsetX, offsetY) = nextOffset obj time in
                      obj & posX +~ offsetX
                          & posY +~ offsetY

position :: Object -> Vector
position obj = (obj^.posX, obj^.posY)

nextOffset :: Object -> Time -> Vector
nextOffset obj time = (obj^.speedX * time, obj^.speedY * time)

moveSegment :: Vector -> Vector -> Segment
moveSegment position offset = (position, vectorAdd position offset)

vectorDiff :: Vector -> Vector -> Vector
vectorDiff (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)

vectorAdd :: Vector -> Vector -> Vector
vectorAdd (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

data Quadrant = TopLeft | BottomLeft | TopRight | BottomRight

quadrant :: Object -> Object -> Quadrant
quadrant dynamic static
  | dynamic^.posY <= static^.posY && dynamic^.posX <= static^.posX = BottomLeft
  | dynamic^.posY > static^.posY && dynamic^.posX <= static^.posX = TopLeft
  | dynamic^.posY <= static^.posY && dynamic^.posX > static^.posX = BottomRight
  | otherwise = TopRight

-- Finds if a dynamic object and a static object will have collided after some
-- given time step. Returns Nothing if there will be no collision.
vectorCollision :: Object -> Time -> Object -> Maybe Collision
vectorCollision dynamic time static = case quadrant dynamic static of
                                           BottomLeft -> closestCollision dynamic bottomIntersect leftIntersect
                                           TopLeft -> closestCollision dynamic topIntersect leftIntersect
                                           BottomRight -> closestCollision dynamic bottomIntersect rightIntersect
                                           TopRight -> closestCollision dynamic topIntersect rightIntersect
  where
    dynamicSegment :: Segment
    dynamicSegment = case quadrant dynamic static of
                          BottomLeft -> moveSegment (topRight dynamic) (nextOffset dynamic time)
                          TopLeft -> moveSegment (bottomRight dynamic) (nextOffset dynamic time)
                          BottomRight -> moveSegment (topLeft dynamic) (nextOffset dynamic time)
                          TopRight -> moveSegment (bottomLeft dynamic) (nextOffset dynamic time)
    topSegment :: Segment
    topSegment = (topLeft static, topRight static)
    bottomSegment :: Segment
    bottomSegment = (bottomLeft static, bottomRight static)
    leftSegment :: Segment
    leftSegment = (bottomLeft static, topLeft static)
    rightSegment :: Segment
    rightSegment = (bottomRight static, topRight static)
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
    distanceFromObj :: Vector -> Float
    distanceFromObj = magV . vectorDiff (position obj)

midX :: Object -> Float
midX obj = obj^.posX + (obj^.width / 2)

midY :: Object -> Float
midY obj = obj^.posY + (obj^.height / 2)

middle :: Object -> Vector
middle obj = (midX obj, midY obj)

bottom :: Object -> Float
bottom obj = obj^.posY

left :: Object -> Float
left obj = obj^.posX

top :: Object -> Float
top obj = obj^.posY + obj^.height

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

-- This is using separating axis theorem (SAT) on squares to do a series of
-- one-dimension tests to see if there is separation along either the X or Y
-- plane between the two objects. If not, the objects overlap and it determines
-- the shortest vector of penetration of o1 into o2 to determine which side the
-- collision was (likely) on, and where to put the collision vector (it's the
-- nearest point outside o2 along the shortest penetration vector).
aabbCollision :: Object -> Time -> Object -> Maybe Collision
aabbCollision dynamic time o2
  | right o1 < left o2 = Nothing
  | left o1 > right o2 = Nothing
  | top o1 < bottom o2 = Nothing
  | bottom o1 > top o2 = Nothing
  | otherwise = Just shortestPenetration
  where
    o1 :: Object
    o1 = moveObject dynamic time
    -- This is a guess, really, based on the assumption that the shortest
    -- penetration distance is likely the side the collision would have occured
    -- on.
    shortestPenetration :: Collision
    shortestPenetration
      | shorterX && leftOf = unsafePrint $ Collision LeftSide (o1^.posX - penetrationX, o1^.posY)
      | shorterX && rightOf = unsafePrint $ Collision RightSide (o1^.posX + penetrationX, o1^.posY)
      | shorterY && below = unsafePrint $ Collision Bottom (o1^.posX, o1^.posY - penetrationY)
      | shorterY && above = unsafePrint $ Collision Top (o1^.posX, o1^.posY + penetrationY)
    shorterX :: Bool
    shorterX = penetrationX <= penetrationY
    shorterY :: Bool
    shorterY = not shorterX
    leftOf :: Bool
    leftOf = midX o1 <= midX o2
    rightOf :: Bool
    rightOf = not leftOf
    below :: Bool
    below = midY o1 <= midY o2
    above :: Bool
    above = not below
    penetrationX :: Float
    penetrationX
      | midX o1 <= midX o2 = right o1 - left o2
      | midX o1 > midX o2 = right o2 - left o1
    penetrationY :: Float
    penetrationY
      | midY o1 <= midY o2 = top o1 - bottom o2
      | midY o1 > midY o2 = top o2 - bottom o1
