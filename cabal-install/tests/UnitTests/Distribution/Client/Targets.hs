module UnitTests.Distribution.Client.Targets
  ( tests
  ) where

import Distribution.Client.Targets
  ( UserConstraint (..)
  , UserConstraintScope (..)
  , UserQualifier (..)
  , readUserConstraint
  )
import Distribution.Package (mkPackageName)
import Distribution.PackageDescription (mkFlagAssignment, mkFlagName)
import Distribution.Version
  ( anyVersion
  , earlierVersion
  , intersectVersionRanges
  , mkVersion
  , orLaterVersion
  , thisVersion
  )

import Distribution.Parsec (explicitEitherParsec, parsec, parsecCommaList)

import Distribution.Solver.Types.OptionalStanza (OptionalStanza (..))
import Distribution.Solver.Types.PackageConstraint (PackageProperty (..))

import Test.Tasty
import Test.Tasty.HUnit

import Data.List (intercalate, isInfixOf)

-- Helper function: makes a test group by mapping each element
-- of a list to a test case.
makeGroup :: String -> (a -> Assertion) -> [a] -> TestTree
makeGroup name f xs =
  testGroup name $
    zipWith testCase (map show [0 :: Integer ..]) (map f xs)

tests :: [TestTree]
tests =
  [ makeGroup
      "readUserConstraint"
      (uncurry readUserConstraintTest)
      exampleConstraints
  , makeGroup
      "parseUserConstraint"
      (uncurry parseUserConstraintTest)
      exampleConstraints
  , makeGroup
      "readUserConstraints"
      (uncurry readUserConstraintsTest)
      [ -- First example only.

        ( case exampleStrs of (e : _) -> e; _ -> error "empty examples"
        , take 1 exampleUcs
        )
      , -- All examples separated by commas.
        (intercalate ", " exampleStrs, exampleUcs)
      ]
  , testGroup
      "readUserConstraint errors"
      [ testCase "colon instead of space" $ do
          let msg = readUserConstraintError "ghc:installed"
          -- The message shows the text that the user typed.
          assertContains "\"ghc:installed\"" msg
          -- The message does not show the internal name of the parser.
          assertNotContains "<eitherParsec>" msg
          -- The message shows examples, and the examples use a space.
          assertContains "- foo installed" msg
      , testCase "unknown property lists all choices" $ do
          let msg = readUserConstraintError "foo bar"
          -- All choices are in the message, not only the last one.
          mapM_
            (\choice -> assertContains choice msg)
            ["\"installed\"", "\"source\"", "\"test\"", "\"bench\""]
      , testCase "missing property" $ do
          let msg = readUserConstraintError "foo"
          assertContains "\"foo\"" msg
          assertNotContains "<eitherParsec>" msg
      ]
  ]
  where
    (exampleStrs, exampleUcs) = unzip exampleConstraints

exampleConstraints :: [(String, UserConstraint)]
exampleConstraints =
  [
    ( "template-haskell installed"
    , UserConstraint
        (UserQualified UserQualToplevel (pn "template-haskell"))
        PackagePropertyInstalled
    )
  ,
    ( "bytestring >= 0"
    , UserConstraint
        (UserQualified UserQualToplevel (pn "bytestring"))
        (PackagePropertyVersion anyVersion)
    )
  ,
    ( "any.directory test"
    , UserConstraint
        (UserAnyQualifier (pn "directory"))
        (PackagePropertyStanzas [TestStanzas])
    )
  ,
    ( "setup.Cabal installed"
    , UserConstraint
        (UserAnySetupQualifier (pn "Cabal"))
        PackagePropertyInstalled
    )
  ,
    ( "process:setup.bytestring ==5.2"
    , UserConstraint
        (UserQualified (UserQualSetup (pn "process")) (pn "bytestring"))
        (PackagePropertyVersion (thisVersion (mkVersion [5, 2])))
    )
  , -- The examples in the error message of 'readUserConstraint'.

    ( "foo >=1.2 && <2"
    , UserConstraint
        (UserQualified UserQualToplevel (pn "foo"))
        ( PackagePropertyVersion
            ( intersectVersionRanges
                (orLaterVersion (mkVersion [1, 2]))
                (earlierVersion (mkVersion [2]))
            )
        )
    )
  ,
    ( "foo source"
    , UserConstraint
        (UserQualified UserQualToplevel (pn "foo"))
        PackagePropertySource
    )
  ,
    ( "foo test"
    , UserConstraint
        (UserQualified UserQualToplevel (pn "foo"))
        (PackagePropertyStanzas [TestStanzas])
    )
  ,
    ( "foo +flag -other"
    , UserConstraint
        (UserQualified UserQualToplevel (pn "foo"))
        (PackagePropertyFlags (mkFlagAssignment [(fn "flag", True), (fn "other", False)]))
    )
  ,
    ( "bar:setup.foo installed"
    , UserConstraint
        (UserQualified (UserQualSetup (pn "bar")) (pn "foo"))
        PackagePropertyInstalled
    )
  , -- flag MUST be prefixed with - or +

    ( "network:setup.containers +foo -bar +baz"
    , UserConstraint
        (UserQualified (UserQualSetup (pn "network")) (pn "containers"))
        ( PackagePropertyFlags
            ( mkFlagAssignment
                [ (fn "foo", True)
                , (fn "bar", False)
                , (fn "baz", True)
                ]
            )
        )
    )
    -- -- TODO: Re-enable UserQualExe tests once we decide on a syntax.
    --
    -- , ("foo:happy:exe.template-haskell test",
    --    UserConstraint (UserQualified (UserQualExe (pn "foo") (pn "happy")) (pn "template-haskell"))
    --                   (PackagePropertyStanzas [TestStanzas]))
  ]
  where
    pn = mkPackageName
    fn = mkFlagName

readUserConstraintTest :: String -> UserConstraint -> Assertion
readUserConstraintTest str uc =
  assertEqual ("Couldn't read constraint: '" ++ str ++ "'") expected actual
  where
    expected = Right uc
    actual = readUserConstraint str

parseUserConstraintTest :: String -> UserConstraint -> Assertion
parseUserConstraintTest str uc =
  assertEqual ("Couldn't parse constraint: '" ++ str ++ "'") expected actual
  where
    expected = Right uc
    actual = explicitEitherParsec parsec str

-- | The error message of 'readUserConstraint'. The test fails if the string
-- is a valid constraint.
readUserConstraintError :: String -> String
readUserConstraintError str =
  case readUserConstraint str of
    Left msg -> msg
    Right uc -> error $ "Expected a parse error for " ++ show str ++ ", got: " ++ show uc

assertContains :: String -> String -> Assertion
assertContains needle haystack =
  assertBool
    ("Expected to find " ++ show needle ++ " in:\n" ++ haystack)
    (needle `isInfixOf` haystack)

assertNotContains :: String -> String -> Assertion
assertNotContains needle haystack =
  assertBool
    ("Expected not to find " ++ show needle ++ " in:\n" ++ haystack)
    (not (needle `isInfixOf` haystack))

readUserConstraintsTest :: String -> [UserConstraint] -> Assertion
readUserConstraintsTest str ucs =
  assertEqual ("Couldn't read constraints: '" ++ str ++ "'") expected actual
  where
    expected = Right ucs
    actual = explicitEitherParsec (parsecCommaList parsec) str
