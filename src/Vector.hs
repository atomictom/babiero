{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module Vector
  (Vector
  , Vec
  , zero
  , vec
  , HasX(..)
  , HasY(..)
  , add
  , sub
  , invert
  , dot
  , mag
  , scale
  , normalize
  , angle
  , unitVectorFromAngle
  , innerAngle
  , rotate
  ) where

import           Control.Lens
import           Graphics.Gloss.Geometry.Angle (normalizeAngle)
import           Text.Printf                   (printf)

type Vector = (Float, Float)
data Vec = Vec{ _x :: Float
              , _y :: Float }
          deriving (Eq, Ord)
$(makeFieldsNoPrefix ''Vec)

instance Show Vec where
  show Vec { _x = x, _y = y} = printf "<%f, %f>" x y

fromVector :: Vec -> (Float, Float)
fromVector Vec {_x = x, _y = y} = (x, y)
{-# INLINE fromVector #-}

toVector :: (Float, Float) -> Vec
toVector (x, y) = Vec {_x = x, _y = y}
{-# INLINE toVector #-}

vec :: Iso' (Float, Float) Vec
vec = iso toVector fromVector
{-# INLINE vec #-}

-- {-# RULES
-- "vec/x"    forall a.  a^.vec.x = fst a
-- "vec/y"    forall a.  a^.vec.y = snd a
--     #-}

zero :: Vector
zero = (0, 0)
{-# INLINE zero #-}

add :: Vector -> Vector -> Vector
add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
{-# INLINE add #-}

sub :: Vector -> Vector -> Vector
sub (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)
{-# INLINE sub #-}

invert :: Vector -> Vector
invert (x, y) = (-x, -y)
{-# INLINE invert #-}

dot :: Vector -> Vector -> Float
dot (x1, y1) (x2, y2) = x1 * x2 + y1 * y2
{-# INLINE dot #-}

mag :: Vector -> Float
mag v = sqrt (dot v v)
{-# INLINE mag #-}

scale :: Float -> Vector -> Vector
scale k (x, y) = (k * x, k * y)
{-# INLINE scale #-}

normalize :: Vector -> Vector
normalize v = scale (1 / mag v) v
{-# INLINE normalize #-}

angle :: Vector -> Float
angle (x, y) = normalizeAngle $ atan2 y x
{-# INLINE angle #-}

unitVectorFromAngle :: Float -> Vector
unitVectorFromAngle r = (cos r, sin r)
{-# INLINE unitVectorFromAngle #-}

innerAngle :: Vector -> Vector -> Float
innerAngle v1 v2 = acos $ dot v1 v2 / (mag v1 * mag v2)
{-# INLINE innerAngle #-}

rotate :: Float -> Vector -> Vector
rotate r (x, y) = (x * cos r -  y * sin r, x * sin r + y * cos r)
{-# INLINE rotate #-}
