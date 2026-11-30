{-# OPTIONS_GHC -Wno-deprecations #-}   -- for importing "Distribution.Compat.Prelude.Internal"

module UnitTests.Distribution.Types.GenericPackageDescription where

import Prelude ()
import Distribution.Compat.Prelude.Internal
import Distribution.Types.CondTree
import Distribution.Types.ConfVar
import Distribution.Types.GenericPackageDescription
import Distribution.Types.PackageComponents

import Test.Tasty
import Test.Tasty.HUnit
import qualified Control.Exception as C

tests :: [TestTree]
tests =
  [ testCase "GenericPackageDescription deepseq" gpdDeepseq
  ]

gpdFields :: [(String, GenericPackageDescription -> GenericPackageDescription)]
gpdFields =
  [ ("gpdPackageHeader",   \gpd -> gpd { gpdPackageHeader   = undefined })
  , ("genPackageFlags",    \gpd -> gpd { genPackageFlags    = undefined })
  , ("gpdComponents",      \gpd -> gpd { gpdComponents      = undefined })
  , ("library",            comps $ \c -> c { library          = undefined })
  , ("subLibraries",       comps $ \c -> c { subLibraries     = undefined })
  , ("foreignLibs",        comps $ \c -> c { foreignLibs      = undefined })
  , ("executables",        comps $ \c -> c { executables      = undefined })
  , ("testSuites",         comps $ \c -> c { testSuites       = undefined })
  , ("benchmarks",         comps $ \c -> c { benchmarks       = undefined })
  ]

-- | Modify the components of a package.
comps
  :: (PackageComponents (CondTree ConfVar) -> PackageComponents (CondTree ConfVar))
  -> GenericPackageDescription -> GenericPackageDescription
comps f gpd = gpd { gpdComponents = f (gpdComponents gpd) }

gpdDeepseq :: Assertion
gpdDeepseq = sequence_
  [ throwsUndefined msg (f emptyGenericPackageDescription) | (msg, f) <- gpdFields ]

throwsUndefined :: NFData a => String -> a -> Assertion
throwsUndefined field a =
  C.catch (C.evaluate (rnf a) >> assertFailure ("Deepseq failed to evaluate " ++ show field))
          (\(C.ErrorCall _) -> return ())
