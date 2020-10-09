{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module Projectile
    ( Projectile
    , mkProjectile
    , age
    ) where

import           Control.Lens
import           Geometry
import           Object
import           Vector

type Time = Float

data Projectile = Projectile { _object :: Object
                             , _age    :: Time }
$(makeFieldsNoPrefix ''Projectile)

mkProjectile :: Vector -> Vector -> Projectile
mkProjectile pos dir = Projectile { _object = movingObject 5 5 pos (scale 500 dir)
                                  , _age = 0 }
