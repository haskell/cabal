module SetupHooks (setupHooks) where

import Distribution.Simple.SetupHooks
import Helper (helper)

setupHooks :: SetupHooks
setupHooks =
  noSetupHooks
    { configureHooks =
        noConfigureHooks
          { preConfPackageHook = Just $ \inputs -> do
              putStrLn ("configuring with " ++ helper)
              return (noPreConfPackageOutputs inputs)
          }
    }
