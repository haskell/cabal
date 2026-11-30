{-# LANGUAGE DataKinds #-}

module Distribution.Types.Executable.Lens
  ( Executable
  , module Distribution.Types.Executable.Lens
  ) where

import Distribution.Compat.Lens
import Distribution.Compat.Prelude
import Prelude ()

import qualified Data.Set as Set

import Distribution.Types.BuildInfo (BuildInfo)
import Distribution.Types.ComponentNameOf (ExecutableName)
import Distribution.Types.Executable (Executable)
import Distribution.Types.ExecutableScope (ExecutableScope)
import Distribution.Utils.Path

import qualified Distribution.Types.Executable as T

modulePath :: Lens' Executable (RelativePath Source File)
modulePath f s = fmap (\x -> s{T.modulePath = x}) (f (T.modulePath s))
{-# INLINE modulePath #-}

exeScope :: Lens' Executable ExecutableScope
exeScope f s = fmap (\x -> s{T.exeScope = x}) (f (T.exeScope s))
{-# INLINE exeScope #-}

exeBuildInfo :: Lens' Executable BuildInfo
exeBuildInfo f s = fmap (\x -> s{T.buildInfo = x}) (f (T.buildInfo s))
{-# INLINE exeBuildInfo #-}

class HasExecutables a where
  -- | Traverse the executables, with their names.
  traverseExecutablesWithKey :: TraversalWithKey' ExecutableName a Executable

-- | Traverse the executables.
traverseExecutables :: HasExecutables a => Traversal' a Executable
traverseExecutables f = traverseExecutablesWithKey (const f)

-- | The names of the executables.
executableNames :: HasExecutables a => a -> Set ExecutableName
executableNames = getConst . traverseExecutablesWithKey (\n _ -> Const (Set.singleton n))
