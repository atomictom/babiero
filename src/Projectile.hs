{-# LANGUAGE DuplicateRecordFields  #-}
{-# LANGUAGE FlexibleInstances      #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TemplateHaskell        #-}

module Projectile
    ( Projectile
    , HasDamage(..)
    , HasAge(..)
    , HasDestroy(..)
    , maxProjectileAge
    , mkProjectile
    ) where

import           Control.Lens
import           Object
import           Vector

type Time = Float

data Projectile = Projectile { _object  :: Object
                             , _damage  :: Int
                             , _destroy :: Bool
                             , _age     :: Time }
$(makeFieldsNoPrefix ''Projectile)

maxProjectileAge :: Float
maxProjectileAge = 5.0

mkProjectile :: Vector -> Vector -> Projectile
mkProjectile pos dir = Projectile { _object = movingObject 5 5 pos (scale 500 dir)
                                  , _damage = 3
                                  , _destroy = False
                                  , _age = 0 }
