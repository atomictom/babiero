{-# LANGUAGE TemplateHaskell #-}

module Menu (
  PauseMenu(..)
  , Menu
  , Rect
  , buttonPosition
  , title
  -- , pos
  , menuWidth
  , menuHeight
  , menuItems
  , pauseMenu
  ) where

import           Control.Lens
import           Data.Monoid

type ScreenSize = (Int, Int)
type Vector = (Float, Float)

data Rect = Rect { _pos        :: Vector
                 , _menuWidth  :: Float
                 , _menuHeight :: Float }
$(makeLenses ''Rect)

data PauseMenu = Continue
               | Exit
               deriving (Show, Enum, Bounded)

data Menu a = Menu { _title     :: String
                   , _menuItems :: [a] }
$(makeLenses ''Menu)

makeMenuFromEnum :: (Show a, Enum a, Bounded a) => String -> Menu a
makeMenuFromEnum title = Menu { _title = title
                              , _menuItems = [minBound..maxBound] }

buttonPosition :: (Show a, Enum a, Bounded a) => ScreenSize -> Menu a -> a -> Rect
buttonPosition (width, height) menu item = Rect { _pos = (buttonX, buttonY)
                                                , _menuWidth = fromIntegral buttonWidth
                                                , _menuHeight = fromIntegral buttonHeight }
  where
    buttonsHeight = height * 2 `div` 3
    buttonWidth = width * 2 `div` 3
    buttonHeight = buttonHeight `div` length (menu^.menuItems) * 2
    index = fromEnum item
    buttonX = fromIntegral $ width - (buttonWidth `div` 2)
    buttonY = fromIntegral $ buttonsHeight - buttonHeight * (2 * index + 1)

pointInRect :: Vector -> Rect -> Bool
pointInRect (x, y) Rect { _pos = (x', y'), _menuWidth = width, _menuHeight = height }
  | x < x' = False
  | x > x' + width = False
  | y < y' = False
  | y > y' + width = False
  | otherwise = True

pauseMenu :: Menu PauseMenu
pauseMenu = makeMenuFromEnum "Pause"

processClick :: (Show a, Enum a, Bounded a) => ScreenSize -> Vector -> Menu a -> Maybe a
processClick size pos menu = getFirst $ mconcat (map (\(item, rect) -> First (clickedButton pos rect item)) (buttons size menu))
  where
    buttons :: (Show a, Enum a, Bounded a) => ScreenSize -> Menu a -> [(a, Rect)]
    buttons size menu = map (\item -> (item, buttonPosition size menu item)) (menu^.menuItems)
    clickedButton :: Vector -> Rect -> a -> Maybe a
    clickedButton pos rect item
      | pointInRect pos rect = Just item
      | otherwise = Nothing
