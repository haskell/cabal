import Test.Cabal.Prelude

import Distribution.Types.Flag (lookupFlagAssignment, mkFlagName)
import Distribution.Types.LocalBuildInfo (flagAssignment)

-- Top-level flags apply to the local packages only: here not to q, which is
-- a package of the project that is not local (it would not be buildable with
-- its flag set).
main = cabalTest $ recordMode DoNotRecord $ withRepo "repo" $ do
  cabal "v2-build" ["p"]
  lbi <- withPlan $ getPlanLocalBuildInfoM "p"
  assertEqual
    "flag foo of p"
    (Just True)
    (lookupFlagAssignment (mkFlagName "foo") (flagAssignment lbi))
