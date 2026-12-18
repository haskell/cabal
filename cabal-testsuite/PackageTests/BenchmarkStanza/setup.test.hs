{-# LANGUAGE CPP #-}
import Test.Cabal.Prelude

import Distribution.Version
import Distribution.Simple.LocalBuildInfo
import Distribution.Package
import Distribution.PackageDescription
import Distribution.Types.UnqualComponentName
import qualified Data.Map as Map
import Control.Monad.IO.Class
import Distribution.Simple.Configure
import Distribution.Utils.Path

main = setupAndCabalTest $ do
    assertOutputDoesNotContain "unknown section type"
        =<< setup' "configure" ["--enable-benchmarks"]
    lbi <- getLocalBuildInfoM
    let (gotBenchmarkName, gotBenchmark) = head $ Map.toList $ benchmarks (packageComponents (localPkgDescr lbi))
    assertEqual "benchmarkName"
                (mkComponentNameOf "dummy")
                gotBenchmarkName
    assertEqual "benchmarkInterface"
                (BenchmarkExeV10 (mkVersion [1,0])
#if MIN_VERSION_Cabal(3,11,0)
                  $ makeRelativePathEx
#endif
                  "dummy.hs")
                (benchmarkInterface gotBenchmark)
    -- NB: Not testing targetBuildDepends (benchmarkBuildInfo gotBenchmark),
    -- as the dependency varies with cabal-install
    assertEqual
        "benchmarkBuildInfo/hsSourceDirs"
        [sameDirectory]
        (hsSourceDirs (benchmarkBuildInfo gotBenchmark))
    return ()
