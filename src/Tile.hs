{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module Tile
    ( Tile
    , TileType(..)
    , HasTileType(..)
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
                 , _object   :: Object }
$(makeFieldsNoPrefix ''Tile)

mkTile :: TileType -> Vector -> Tile
mkTile tiletype pos = Tile { _tileType = tiletype
                           , _object = staticObject tileSize tileSize pos }
