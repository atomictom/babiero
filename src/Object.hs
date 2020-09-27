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

import           Control.Applicative          ((<|>))
import           Control.Lens
import           Data.List                    (foldl')
import           Graphics.Gloss.Data.Vector   (magV, mulSV)
import           Graphics.Gloss.Geometry.Line
import           System.IO.Unsafe             (unsafePerformIO)
import           Text.Printf

unsafePrint :: Show a => a -> a
unsafePrint a = seq (unsafePerformIO (print a)) a

unsafePrintf :: (PrintfArg a, Show a) => String -> a -> a
unsafePrintf s a = seq (unsafePerformIO (putStrLn (printf s a))) a

debug :: Show a => String -> a -> a
debug s a = seq (unsafePerformIO (putStrLn (s ++ show a))) a

type Vector = (Float, Float)
type Time = Float
type Segment = (Vector, Vector)

-- The origin of an object is the bottom left corner (that is, the _posX is the
-- left side of the object and the _posY is the bottom of the object).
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
    allCollisions = map (timeIntervalCollision dynamic 0) statics ++ map (timeIntervalCollision dynamic time) statics
    -- allCollisions = map (timeIntervalCollision dynamic time) statics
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

vectorDiff :: Vector -> Vector -> Vector
vectorDiff (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)

vectorAdd :: Vector -> Vector -> Vector
vectorAdd (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

data Quadrant = Zero | TopRight | BottomRight | TopLeft | BottomLeft

quadrant :: Vector -> Quadrant
quadrant (x, y)
  | x == 0 && y == 0 = Zero
  | x > 0 && y > 0 = TopRight
  | x > 0 && y < 0 = BottomRight
  | x < 0 && y > 0 = TopLeft
  | otherwise = BottomLeft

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

posV :: Object -> Vector
posV obj = (obj^.posX, obj^.posY)

speedV :: Object -> Vector
speedV obj = (obj^.speedX, obj^.speedY)

accV :: Object -> Vector
accV obj = (obj^.accX, obj^.accY)

type Interval = (Float, Float)

timeIntervalCollision :: Object -> Time -> Object -> Maybe Collision
timeIntervalCollision dynamic time static = do
  (minT, maxT) <- timeInterval
  aabbCollision dynamic (debug "adjustedTime: " $ minT * debug "originalTime: " time) static
  where
    movedX = dynamic^.speedX * time
    movedY = dynamic^.speedY * time
    dynamicMinX = min (left dynamic) (left dynamic + movedX)
    dynamicMaxX = max (right dynamic) (right dynamic + movedX)
    dynamicMinY = min (bottom dynamic) (bottom dynamic + movedY)
    dynamicMaxY = max (top dynamic) (top dynamic + movedY)
    overlap :: Interval -> Interval -> Maybe Interval
    overlap (a1, a2) (b1, b2)
      | a1 > a2 = overlap (a2, a1) (b1, b2)
      | b1 > b2 = overlap (a1, a2) (b2, b1)
      | a2 < b1 = Nothing
      | b2 < a1 = Nothing
      | otherwise = Just (max a1 b1, min a2 b2)
    overlapX = overlap (dynamicMinX, dynamicMaxX) (left static, right static)
    overlapY = overlap (dynamicMinY, dynamicMaxY) (bottom static, top static)
    cap :: Float -> Float
    cap x
      | x < 0 || x > 1 = 1
      | otherwise = x
    timeInterval :: Maybe Interval
    timeInterval = do
      (overlapMinX, overlapMaxX) <- debug "overlapX: " overlapX
      (overlapMinY, overlapMaxY) <- debug "overlapY: " overlapY
      let intervalTimeMinX = debug "intervalTimeMinX: " $ case compare movedX 0 of
                                  EQ -> 0
                                  GT -> (overlapMinX - (dynamic^.posX + dynamic^.width)) / movedX
                                  LT -> (overlapMaxX - dynamic^.posX) / movedX
      let intervalTimeMaxX = debug "intervalTimeMaxX: " $ case compare movedX 0 of
                                  EQ -> 1
                                  GT -> (overlapMaxX - dynamic^.posX) / movedX
                                  LT -> (overlapMinX - (dynamic^.posX + dynamic^.width)) / movedX
      let intervalTimeMinY = debug "intervalTimeMinY: " $ case compare movedY 0 of
                                  EQ -> 0
                                  GT -> (overlapMinY - (dynamic^.posY + dynamic^.height)) / movedY
                                  LT -> (overlapMaxY - (debug "Dynamic: " dynamic^.posY)) / debug "movedY: " movedY
      let intervalTimeMaxY = debug "intervalTimeMaxY: " $ case compare movedY 0 of
                                  EQ -> 1
                                  GT -> (overlapMaxY - dynamic^.posY) / movedY
                                  LT -> (overlapMinY - (dynamic^.posY + dynamic^.height)) / movedY
      debug "timeInterval: " $ overlap (intervalTimeMinX, intervalTimeMaxX) (intervalTimeMinY, intervalTimeMaxY)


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
      | shorterX && leftOf = Collision LeftSide (o1^.posX - penetrationX, o1^.posY)
      | shorterX && rightOf = Collision RightSide (o1^.posX + penetrationX, o1^.posY)
      | shorterY && below = Collision Bottom (o1^.posX, o1^.posY - penetrationY)
      | shorterY && above = Collision Top (o1^.posX, o1^.posY + penetrationY)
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
