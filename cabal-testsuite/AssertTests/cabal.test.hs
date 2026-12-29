import Test.Cabal.Prelude
import Control.Exception (ErrorCall, try)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import System.Directory
import System.Exit

mkResult :: String -> Result
mkResult = Result ExitSuccess "run"

main = cabalTest . recordMode RecordMarked $ do
  let log = recordHeader . pure

  msg <- readFileVerbatim "msg.expect.txt"
  let out = mkResult msg
  let msgSingle = lineBreaksToSpaces msg

  log "Multiline string marking:"
  mapM_ log (lines . delimitLines $ encodeLf msg)
  assertOn isInfixOf multilineNeedleHaystack msg out
  assertOutputContainsVerbatim msg out
  assertOutputContains msg out

  assertOutputMatches "^When.*from:$" out
  assertOutputMatches "no[-]{1,1}pkg-here" out

  assertOutputMatches "else\\.project" out
  assertOutputMatches "else\\/else" out

  assertOutputMatches "^The f[lo]{4,}wing[[:space:]]errors[ ]{1,1}occurred[:]*$" out

  assertOutputMatches " errors " out
  assertOutputDoesNotMatch " error " out

  assertOutputMatches "[[:space:]]+errors[[:space:]]+" out
  assertOutputDoesNotMatch "[[:space:]]+error[[:space:]]+" out

  -- When the regex does match, assertOutputDoesNotMatch has to fail.
  matched <- liftIO (try (assertOutputDoesNotMatch "[[:space:]]+errors[[:space:]]+" out) :: IO (Either ErrorCall ()))
  assertBool "assertOutputDoesNotMatch should fail when the regex matches" (isLeft matched)

  log "Pseudo multiline string marking:"
  mapM_ log (lines . delimitLines $ encodeLf msgSingle)
  assertOn isInfixOf multilineNeedleHaystack{expectNeedleInHaystack = False} msgSingle out
  assertOutputDoesNotContain msgSingle out

  -- With spaces for its line breaks, the text is not in the output verbatim.
  notVerbatim <- liftIO (try (assertOutputContainsVerbatim msgSingle out) :: IO (Either ErrorCall ()))
  assertBool "assertOutputContainsVerbatim should fail when the line breaks differ" (isLeft notVerbatim)

  return ()
