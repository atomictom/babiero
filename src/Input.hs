{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module Input
    ( Input
    , HasInput(..)
    , moveLeft
    , moveRight
    , fastExit
    , jump
    , aim
    , respawn
    , shoot
    , pause
    , unpause
    , initInput
    ) where

import           Control.Lens
import           Vector

data Input = Input { _moveLeft  :: Bool
                   , _moveRight :: Bool
                   , _jump      :: Bool
                   , _fastExit  :: Bool
                   , _pause     :: Bool
                   , _unpause   :: Bool
                   , _aim       :: Vector
                   , _respawn   :: Bool
                   , _shoot     :: Bool }
           deriving (Show)
$(makeFieldsNoPrefix ''Input)

class HasInput s a | s -> a where
  input :: Lens' s a

initInput :: Input
initInput = Input { _moveLeft = False
                  , _moveRight = False
                  , _jump = False
                  , _fastExit = False
                  , _pause = False
                  , _unpause = False
                  , _respawn = False
                  , _shoot = False
                  , _aim = (0, 0) }
