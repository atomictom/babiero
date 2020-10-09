{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module Geometry
  ( Rect
  , HasRect(..)
  , HasPos(..)
  , HasWidth(..)
  , HasHeight(..)
  , Rectangular(..)
  , makeRect
  , pointInRect
  ) where

import           Control.Lens
import           Vector

data Rect = Rect { _pos    :: Vector
                 , _width  :: Float
                 , _height :: Float }
          deriving (Show, Eq)
$(makeFieldsNoPrefix ''Rect)

class HasRect s a | s -> a where
  rect :: Lens' s a

makeRect :: Vector -> Float -> Float -> Rect
makeRect pos width height = Rect { _pos = pos
                                 , _width = width
                                 , _height = height }
{-# INLINE makeRect #-}

pointInRect :: Vector -> Rect -> Bool
pointInRect (x, y) Rect { _pos = (x', y'), _width = width, _height = height }
  | x < x' = False
  | x > x' + width = False
  | y < y' = False
  | y > y' + height = False
  | otherwise = True
{-# INLINE pointInRect #-}


class Rectangular a where
  toRect :: a -> Rect

  midX :: a -> Float
  midX = midX . toRect
  {-# INLINE midX #-}

  midY :: a -> Float
  midY = midY . toRect
  {-# INLINE midY #-}

  middle :: a -> Vector
  middle = middle . toRect
  {-# INLINE middle #-}

  bottom :: a -> Float
  bottom = bottom . toRect
  {-# INLINE bottom #-}

  left :: a -> Float
  left = left . toRect
  {-# INLINE left #-}

  top :: a -> Float
  top = top . toRect
  {-# INLINE top #-}

  right :: a -> Float
  right = right . toRect
  {-# INLINE right #-}

  topRight :: a -> Vector
  topRight = topRight . toRect
  {-# INLINE topRight #-}

  topLeft :: a -> Vector
  topLeft = topLeft . toRect
  {-# INLINE topLeft #-}

  bottomRight :: a -> Vector
  bottomRight = bottomRight . toRect
  {-# INLINE bottomRight #-}

  bottomLeft :: a -> Vector
  bottomLeft = bottomLeft . toRect
  {-# INLINE bottomLeft #-}

instance Rectangular Rect where
  toRect = id
  {-# INLINE toRect #-}
  midX rect = rect^.pos.vec.x + (rect^.width / 2)
  {-# INLINE midX #-}
  midY rect = rect^.pos.vec.y + (rect^.height / 2)
  {-# INLINE midY #-}
  middle rect = (midX rect, midY rect)
  {-# INLINE middle #-}
  bottom rect = rect^.pos.vec.y
  {-# INLINE bottom #-}
  left rect = rect^.pos.vec.x
  {-# INLINE left #-}
  top rect = rect^.pos.vec.y + rect^.height
  {-# INLINE top #-}
  right rect = rect^.pos.vec.x + rect^.width
  {-# INLINE right #-}
  topRight rect = (right rect, top rect)
  {-# INLINE topRight #-}
  topLeft rect = (left rect, top rect)
  {-# INLINE topLeft #-}
  bottomRight rect = (right rect, bottom rect)
  {-# INLINE bottomRight #-}
  bottomLeft rect = (left rect, bottom rect)
  {-# INLINE bottomLeft #-}
