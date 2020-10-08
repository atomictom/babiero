{-# LANGUAGE ApplicativeDo          #-}
{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE RankNTypes             #-}
{-# LANGUAGE TemplateHaskell        #-}

module Object
    ( Object(Object)
    , staticObject
    , movingObject
    , vel
    , acc
    , grounded
    , tick
    ) where

import           Control.Applicative          ((<|>))
import           Control.Lens
import           Data.List                    (foldl')
import           Geometry
import           Graphics.Gloss.Data.Vector   (magV, mulSV)
import           Graphics.Gloss.Geometry.Line
import           System.IO.Unsafe             (unsafePerformIO)
import           Text.Printf
import           Vector

unsafePrint :: Show a => a -> a
-- unsafePrint a = seq (unsafePerformIO (print a)) a
unsafePrint = id

unsafePrintf :: (PrintfArg a, Show a) => String -> a -> a
-- unsafePrintf s a = seq (unsafePerformIO (putStrLn (printf s a))) a
unsafePrintf s = id

debug :: Show a => String -> a -> a
-- debug s a = seq (unsafePerformIO (putStrLn (s ++ show a))) a
debug s = id

type Time = Float
type Segment = (Vector, Vector)

-- The origin of an object is the bottom left corner (that is, the _posX is the
-- left side of the object and the _posY is the bottom of the object).
data Object = Object { _rect     :: Rect
                     , _vel      :: Vector
                     , _acc      :: Vector
                     , _grounded :: Bool }
            deriving (Show, Eq)
$(makeFieldsNoPrefix ''Object)

instance Rectangular Object where
  toRect obj = obj^.rect

data Side = Top | Bottom | LeftSide | RightSide
          deriving (Show, Eq)
data Collision = Collision { _side          :: Side
                           -- vector is the position of the object just before collision
                           , _vector        :: Vector
                           , _fractionMoved :: Float }
               deriving (Show, Eq)
$(makeLenses ''Collision)

gravity :: Float
gravity = -240

staticObject :: Float -> Float -> Float -> Float -> Object
staticObject width height x y = Object { _rect = makeRect (x, y) width height
                                       , _vel = zero
                                       , _acc = zero
                                       , _grounded = False }

movingObject :: Float -> Float -> Vector -> Vector -> Object
movingObject width height pos@(x, y) v = staticObject width height x y & vel .~ v

class Colliding a b where
  collision :: (a, b) -> (a, b)

tick :: [Object] -> Object -> Time -> Object
tick statics dynamic time = updatePosition (updateSpeed (applyGravity dynamic time) time) time
  where
    updatePosition :: Object -> Time -> Object
    updatePosition obj time =
      case dynamicClosestCollision statics dynamic time of
           Nothing -> moveObject obj time & grounded .~ False
           Just c -> let (newX, newY) = adjustForSide obj c
                     in obj & rect.pos.vec.x .~ newX
                            & rect.pos.vec.y .~ newY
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
    speedLensForSide Top       = vel.vec.y
    speedLensForSide Bottom    = vel.vec.y
    speedLensForSide LeftSide  = vel.vec.x
    speedLensForSide RightSide = vel.vec.x
    accLensForSide :: Side -> Lens' Object Float
    accLensForSide Top       = acc.vec.y
    accLensForSide Bottom    = acc.vec.y
    accLensForSide LeftSide  = acc.vec.x
    accLensForSide RightSide = acc.vec.x
    updateSpeed :: Object -> Time -> Object
    updateSpeed obj time = obj
                         & vel.vec.x +~ (obj^.acc.vec.x * time)
                         & vel.vec.y +~ (obj^.acc.vec.y * time)
    applyGravity :: Object -> Time -> Object
    applyGravity obj time = obj & acc.vec.y +~ (gravity * time)


moveObject :: Object -> Time -> Object
moveObject obj time = let (offsetX, offsetY) = nextOffset obj time in
                      obj & rect.pos.vec.x +~ offsetX
                          & rect.pos.vec.y +~ offsetY

nextOffset :: Object -> Time -> Vector
nextOffset obj time = (obj^.vel.vec.x * time, obj^.vel.vec.y * time)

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
    distanceFromObj = mag . sub (obj^.rect.pos)

type Interval = (Float, Float)

timeIntervalCollision :: Object -> Time -> Object -> Maybe Collision
timeIntervalCollision dynamic time static = do
  (minT, maxT) <- timeInterval
  collision <- aabbCollision dynamic (minT * time) static
  return $ collision & fractionMoved .~ minT
  where
    movedX = dynamic^.vel.vec.x * time
    movedY = dynamic^.vel.vec.y * time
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
      (overlapMinX, overlapMaxX) <- overlapX
      (overlapMinY, overlapMaxY) <- overlapY
      let intervalTimeMinX = case compare movedX 0 of
                                  EQ -> 0
                                  GT -> (overlapMinX - (dynamic^.rect.pos.vec.x + dynamic^.rect.width)) / movedX
                                  LT -> (overlapMaxX - dynamic^.rect.pos.vec.x) / movedX
      let intervalTimeMaxX = case compare movedX 0 of
                                  EQ -> 1
                                  GT -> (overlapMaxX - dynamic^.rect.pos.vec.x) / movedX
                                  LT -> (overlapMinX - (dynamic^.rect.pos.vec.x + dynamic^.rect.width)) / movedX
      let intervalTimeMinY = case compare movedY 0 of
                                  EQ -> 0
                                  GT -> (overlapMinY - (dynamic^.rect.pos.vec.y + dynamic^.rect.height)) / movedY
                                  LT -> (overlapMaxY - (dynamic^.rect.pos.vec.y)) / movedY
      let intervalTimeMaxY = case compare movedY 0 of
                                  EQ -> 1
                                  GT -> (overlapMaxY - dynamic^.rect.pos.vec.y) / movedY
                                  LT -> (overlapMinY - (dynamic^.rect.pos.vec.y + dynamic^.rect.height)) / movedY
      overlap (intervalTimeMinX, intervalTimeMaxX) (intervalTimeMinY, intervalTimeMaxY)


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
      | shorterX && leftOf = Collision LeftSide (o1^.rect.pos.vec.x - penetrationX, o1^.rect.pos.vec.y) 0
      | shorterX && rightOf = Collision RightSide (o1^.rect.pos.vec.x + penetrationX, o1^.rect.pos.vec.y) 0
      | shorterY && below = Collision Bottom (o1^.rect.pos.vec.x, o1^.rect.pos.vec.y - penetrationY) 0
      | shorterY && above = Collision Top (o1^.rect.pos.vec.x, o1^.rect.pos.vec.y + penetrationY) 0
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
