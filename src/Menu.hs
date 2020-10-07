{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module Menu (
  PauseMenuAction(..)
  , Menu
  , Button
  , HasAction(..)
  , title
  , buttons
  , selection
  , pauseMenu
  ) where

import           Control.Lens
import           Data.Monoid
import           Geometry
import           Vector

type ScreenSize = (Int, Int)

data PauseMenuAction = Continue
                     | Exit
               deriving (Show, Enum, Bounded)
$(makePrisms ''PauseMenuAction)

data Button a = Button { _rect   :: Rect
                       , _action :: a }
$(makeFieldsNoPrefix ''Button)

instance Rectangular (Button a) where
  toRect button = button^.rect

makeButton :: a -> Vector -> Button a
makeButton action pos = Button { _rect = bounds
                               , _action = action }
  where
    bounds = makeRect pos 200 50

data Menu a = Menu { _title     :: String
                   , _buttons   :: [Button a]
                   , _selection :: Maybe a }
$(makeLenses ''Menu)

pauseMenu :: Menu PauseMenuAction
pauseMenu = Menu { _title = "Pause"
                 , _buttons = buttons
                 , _selection = Nothing }
  where
    buttons :: [Button PauseMenuAction]
    buttons = [ makeButton Continue (-100, -80)
              , makeButton Exit (-100, -150) ]
