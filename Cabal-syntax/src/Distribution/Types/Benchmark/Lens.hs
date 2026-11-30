module Distribution.Types.Benchmark.Lens
  ( Benchmark
  , module Distribution.Types.Benchmark.Lens
  ) where

import Distribution.Compat.Lens
import Distribution.Compat.Prelude
import Prelude ()

import qualified Data.Set as Set

import Distribution.Types.Benchmark (Benchmark)
import Distribution.Types.BenchmarkInterface (BenchmarkInterface)
import Distribution.Types.BuildInfo (BuildInfo)
import Distribution.Types.ComponentNameOf (BenchmarkName)

import qualified Distribution.Types.Benchmark as T

benchmarkInterface :: Lens' Benchmark BenchmarkInterface
benchmarkInterface f s = fmap (\x -> s{T.benchmarkInterface = x}) (f (T.benchmarkInterface s))
{-# INLINE benchmarkInterface #-}

benchmarkBuildInfo :: Lens' Benchmark BuildInfo
benchmarkBuildInfo f s = fmap (\x -> s{T.benchmarkBuildInfo = x}) (f (T.benchmarkBuildInfo s))
{-# INLINE benchmarkBuildInfo #-}

class HasBenchmarks a where
  -- | Traverse the benchmarks, with their names.
  traverseBenchmarksWithKey :: TraversalWithKey' BenchmarkName a Benchmark

-- | Traverse the benchmarks.
traverseBenchmarks :: HasBenchmarks a => Traversal' a Benchmark
traverseBenchmarks f = traverseBenchmarksWithKey (const f)

-- | The names of the benchmarks.
benchmarkNames :: HasBenchmarks a => a -> Set BenchmarkName
benchmarkNames = getConst . traverseBenchmarksWithKey (\n _ -> Const (Set.singleton n))
