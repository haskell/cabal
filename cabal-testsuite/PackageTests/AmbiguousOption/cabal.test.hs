import Data.List (isInfixOf)
import Test.Cabal.Prelude

-- When an abbreviation of an option is ambiguous, the candidates are listed
-- in the layout of the help. The names are in one column and the
-- descriptions, which begin with a hash, are in another.
main = cabalTest . recordMode DoNotRecord $ do
  res <- fails $ cabal' "v2-build" ["--keep"]
  readFileVerbatim "keep.expect.txt"
    >>= flip (assertOn isInfixOf multilineNeedleHaystack) res
