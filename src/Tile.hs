{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module Tile
    ( Tile
    , TileType(..)
    , HasTileType(..)
    , HasHealth(..)
    , mkTile
    , tileSize
    ) where

import           Control.Lens
import           Object
import           Vector

tileSize = 20 :: Float

data TileType = Stone
              | Dirt
              deriving (Show, Enum)

data Tile = Tile { _tileType :: TileType
                 -- Nothing means it's indestructible
                 , _health   :: Maybe Int
                 , _object   :: Object }
$(makeFieldsNoPrefix ''Tile)

tileHealth :: TileType -> Maybe Int
tileHealth Stone = Nothing
tileHealth Dirt  = Just 10

mkTile :: TileType -> Vector -> Tile
mkTile tiletype pos = Tile { _tileType = tiletype
                           , _health = tileHealth tiletype
                           , _object = staticObject tileSize tileSize pos }
