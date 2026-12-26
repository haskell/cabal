{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}

module Distribution.Types.ComponentNameOf
  ( ComponentNameOf (..)
  , componentNameOfUnqual
  , mkComponentNameOf
  , unComponentNameOf
  , castComponentNameOf
  , SubLibraryName
  , ForeignLibName
  , ExecutableName
  , TestSuiteName
  , BenchmarkName
  ) where

import Distribution.Compat.Prelude
import Prelude ()

import Distribution.Parsec
import Distribution.Pretty
import Distribution.Types.ComponentKind
import Distribution.Types.UnqualComponentName

-- | The name of a component of kind @k@.
--
-- The names of different kinds of component are different types, so that,
-- say, an executable's name can't be used to look up a test suite.
newtype ComponentNameOf (k :: ComponentKind) = ComponentNameOf UnqualComponentName
  deriving
    ( Generic
    , Read
    , Show
    , Eq
    , Ord
    , Data
    , NFData
    , Semigroup
    , Monoid -- TODO: bad enabler of bad monoids, as for UnqualComponentName
    )

-- | The name of a sub-library.
--
-- This is only sub-library because the main library has no name, and cannot be represented this way.
type SubLibraryName = ComponentNameOf 'LibKind

-- | The name of a foreign library.
type ForeignLibName = ComponentNameOf 'FLibKind

-- | The name of an executable.
type ExecutableName = ComponentNameOf 'ExeKind

-- | The name of a test suite.
type TestSuiteName = ComponentNameOf 'TestKind

-- | The name of a benchmark.
type BenchmarkName = ComponentNameOf 'BenchKind

mkComponentNameOf :: String -> ComponentNameOf k
mkComponentNameOf = ComponentNameOf . mkUnqualComponentName

componentNameOfUnqual :: ComponentNameOf k -> UnqualComponentName
componentNameOfUnqual (ComponentNameOf n) = n

unComponentNameOf :: ComponentNameOf k -> String
unComponentNameOf = unUnqualComponentName . componentNameOfUnqual

-- | Use the name of a component of one kind as that of another kind.
--
-- This is for the few places that deliberately do so, for example to build a
-- test suite as an executable.
castComponentNameOf :: ComponentNameOf k -> ComponentNameOf k'
castComponentNameOf = ComponentNameOf . componentNameOfUnqual

instance IsString (ComponentNameOf k) where
  fromString = mkComponentNameOf

instance Binary (ComponentNameOf k)
instance Typeable k => Structured (ComponentNameOf k)

instance Pretty (ComponentNameOf k) where
  pretty = pretty . componentNameOfUnqual

instance Parsec (ComponentNameOf k) where
  parsec = ComponentNameOf <$> parsec
