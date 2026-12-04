{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}

module Distribution.Types.ComponentKind
  ( ComponentKind (..)
  ) where

import Distribution.Compat.Prelude
import Prelude ()

-- | The kinds of component a package can have.
--
-- Promoted, it also indexes 'Distribution.Types.ComponentNameOf.ComponentNameOf',
-- so that the name of one kind of component can't be used for another.
data ComponentKind = LibKind | FLibKind | ExeKind | TestKind | BenchKind
  deriving (Generic, Eq, Ord, Show, Read, Enum, Bounded, Data)

instance Binary ComponentKind
instance Structured ComponentKind
instance NFData ComponentKind
