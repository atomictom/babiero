{-# LANGUAGE TemplateHaskell #-}

module Geometry
  ( Rectangular(..)
  , Rect
  , makeRect
  , pos
  , width
  , height
  ) where

import           Control.Lens
import           Vector

data Rect = Rect { _pos    :: Vector
                 , _width  :: Float
                 , _height :: Float }
          deriving (Show, Eq)
$(makeLenses ''Rect)

makeRect :: Vector -> Float -> Float -> Rect
makeRect pos width height = Rect { _pos = pos
                                 , _width = width
                                 , _height = height }

class Rectangular a where
  toRect :: a -> Rect

  midX :: a -> Float
  midX = midX . toRect

  midY :: a -> Float
  midY = midY . toRect

  middle :: a -> Vector
  middle = middle . toRect

  bottom :: a -> Float
  bottom = bottom . toRect

  left :: a -> Float
  left = left . toRect

  top :: a -> Float
  top = top . toRect

  right :: a -> Float
  right = right . toRect

  topRight :: a -> Vector
  topRight = topRight . toRect

  topLeft :: a -> Vector
  topLeft = topLeft . toRect

  bottomRight :: a -> Vector
  bottomRight = bottomRight . toRect

  bottomLeft :: a -> Vector
  bottomLeft = bottomLeft . toRect

instance Rectangular Rect where
  toRect = id
  midX rect = rect^.pos.vec.x + (rect^.width / 2)
  midY rect = rect^.pos.vec.y + (rect^.height / 2)
  middle rect = (midX rect, midY rect)
  bottom rect = rect^.pos.vec.y
  left rect = rect^.pos.vec.x
  top rect = rect^.pos.vec.y + rect^.height
  right rect = rect^.pos.vec.x + rect^.width
  topRight rect = (right rect, top rect)
  topLeft rect = (left rect, top rect)
  bottomRight rect = (right rect, bottom rect)
  bottomLeft rect = (left rect, bottom rect)
