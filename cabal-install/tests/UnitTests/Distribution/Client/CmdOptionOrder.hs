-- | Tests of which options of a command depend on the order they are given
-- in.
--
-- The options are sorted into groups. Options in different groups can be
-- given in any order with the same result. Within a group the order
-- matters, as with @--enable-tests --disable-tests@, where the last one
-- wins.
--
-- Most groups are a single option. 'sharedGroups' lists the others. An
-- option that starts to depend on an option outside its group fails
-- 'orderTest', and a group that no longer needs to be one fails
-- 'groupsTest'.
module UnitTests.Distribution.Client.CmdOptionOrder (tests) where

import Distribution.Client.Cmd.UI (SomeCommand (..))
import Distribution.Client.Main (v2Commands)
import Distribution.ReadE (runReadE)
import Distribution.Simple.Command
  ( CommandUI (..)
  , OptDescr (..)
  , OptionField (..)
  , ShowOrParseArgs (ParseArgs)
  , commandShowOptions
  )
import Distribution.Utils.Generic (ordNub)

import UnitTests.Distribution.Client.CmdUI (sampleValues)

import Control.Applicative ((<|>))
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (filterM)
import Data.Either (isRight)
import Data.List (find, isSuffixOf, mapAccumL)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

tests :: [TestTree]
tests =
  [ testGroup "options in different groups can be given in any order" (map orderTest v2Commands)
  , testGroup "every option in a shared group depends on another in it" (map groupsTest v2Commands)
  ]

-- | The groups of more than one option, by option name, besides those that
-- 'programGroup' finds.
sharedGroups :: [[String]]
sharedGroups =
  [ -- Two names for one setting.
    ["only-dependencies", "dependencies-only"]
  , -- Both set the solver's preference for versions.
    ["prefer-oldest", "prefer-version"]
  , -- Whether --ignore-project takes effect depends on whether the other
    -- two came before it, see #12651.
    ["project-dir", "project-file", "ignore-project"]
  ]

-- | The singular and plural options for the arguments to pass on, such as
-- @--ghc-option@ and @--ghc-options@ or @--test-option@ and
-- @--test-options@, add to one list. The arguments are passed on in the
-- order they were given.
programGroup :: String -> Maybe String
programGroup name
  | "-options" `isSuffixOf` name = Just (init name)
  | "-option" `isSuffixOf` name = Just name
  | otherwise = Nothing

-- | The group an option is in, named after one of its options.
groupOf :: String -> String
groupOf name =
  fromMaybe name (programGroup name <|> (listToMaybe =<< find (name `elem`) sharedGroups))

-- | An option with a value, as it could be given on the command line, and
-- what it does to the flags.
data Edit flags = Edit
  { editOption :: String
  -- ^ The name of the option.
  , editLabel :: String
  -- ^ The option as it would be typed.
  , editSetter :: flags -> flags
  }

instance Show (Edit flags) where
  show = editLabel

-- | Each option of the command with one or two values. An option that takes
-- an argument gets two values, so that a list the option adds to shows the
-- order they were added in.
--
-- Some readers accept a value that is only found to be bad when the flags
-- are shown, so each candidate is tried on the default flags first.
edits :: CommandUI flags -> IO [Edit flags]
edits command = concat <$> traverse keepValid candidates
  where
    keepValid (keep, cs) = take keep <$> filterM valid cs
    valid e = isRight <$> (try (evaluate (length (concat (shown command [e])))) :: IO (Either SomeException Int))

    candidates =
      [ (keep, [Edit name lbl setter | (lbl, setter) <- cs])
      | (n, OptionField name descrs) <- zip [0 :: Int ..] (commandOptions command ParseArgs)
      , descr <- descrs
      , (keep, cs) <- descrEdits n descr
      ]

    descrEdits n descr = case descr of
      ReqArg _ names _ reader _ -> [(2, withValues n names reader)]
      OptArg _ names _ reader def _ -> [(1, [(spelling names, def)]), (1, withValues n names reader)]
      ChoiceOpt choices -> [(1, [(spelling names, setter)]) | (_, names, setter, _) <- choices]
      BoolOpt _ true false set _ -> [(1, [(spelling names, set value)]) | (names, value) <- [(true, True), (false, False)], names /= ([], [])]

    withValues n names reader = [(spelling names ++ "=" ++ value, setter) | value <- values n, Right setter <- [runReadE reader value]]

    -- Values of its own for an option that takes any text, then the sample
    -- values for the options that are particular.
    values n = ["a" ++ show n, "b" ++ show n] ++ sampleValues ++ ["2", "never", "foo ==2.0"]

    spelling (shorts, longs) = case (longs, shorts) of
      (long : _, _) -> "--" ++ long
      (_, short : _) -> ['-', short]
      _ -> ""

-- | The flags after the options are given in this order, shown as options.
shown :: CommandUI flags -> [Edit flags] -> [String]
shown command =
  commandShowOptions command . foldr editSetter (commandDefaultFlags command) . reverse

-- | Some options in one order and in another. The second order keeps the
-- options of each group in the order they have in the first.
data Orders flags = Orders [(Int, Edit flags)] [(Int, Edit flags)]

instance Show (Orders flags) where
  show (Orders xs ys) = unlines [unwords (map (show . snd) xs), unwords (map (show . snd) ys)]

-- | Either a few options, so that one cannot hide what another does, or up
-- to all of them.
genOrders :: [Edit flags] -> Gen (Orders flags)
genOrders es = do
  count <- oneof [choose (2, 4), choose (2, length es)]
  xs <- take count <$> shuffle (zip [0 ..] es)
  ys <- shuffle xs
  pure (Orders xs (withinGroups xs ys))

-- | Put the options of each group back in the order they have in the first
-- list, leaving each group at the positions it has in the second.
withinGroups :: [(Int, Edit flags)] -> [(Int, Edit flags)] -> [(Int, Edit flags)]
withinGroups xs = snd . mapAccumL next (Map.fromListWith (flip (++)) [(group x, [x]) | x <- xs])
  where
    group = groupOf . editOption . snd
    next queues y = case Map.lookup (group y) queues of
      Just (x : rest) -> (Map.insert (group y) rest queues, x)
      _ -> (queues, y)

-- | Leave one option out of both orders.
shrinkOrders :: Orders flags -> [Orders flags]
shrinkOrders (Orders xs ys) =
  [Orders (without i xs) (without i ys) | length xs > 2, (i, _) <- xs]
  where
    without i = filter ((/= i) . fst)

-- | Any number of the options give the same flags in any order that keeps
-- the order within each group.
orderTest :: SomeCommand action -> TestTree
orderTest (SomeCommand command _) =
  withResource (edits command) (const (pure ())) $ \getEdits ->
    testProperty (commandName command) . idempotentIOProperty $ do
      es <- getEdits
      pure . forAllShrink (genOrders es) shrinkOrders $ \(Orders xs ys) ->
        shown command (map snd xs) === shown command (map snd ys)

-- | Each option in a group of more than one must depend on the order it has
-- with another option of the group, or it does not belong in the group. A
-- group of 'sharedGroups' is only checked for a command that has all of its
-- options, as not every command has @--ignore-project@.
groupsTest :: SomeCommand action -> TestTree
groupsTest (SomeCommand command _) =
  testCase (commandName command) $ do
    es <- edits command
    let byGroup = Map.fromListWith (flip (++)) [(groupOf (editOption e), [e]) | e <- es]
        independent =
          [ name
          | members <- Map.elems byGroup
          , let names = ordNub (map editOption members)
          , length names > 1
          , all (all (`elem` names)) (filter (any (`elem` names)) sharedGroups)
          , name <- names
          , and
              [ shown command [a, b] == shown command [b, a]
              | a <- members
              , editOption a == name
              , b <- members
              , editOption b /= name
              ]
          ]
    assertEqual "options that do not depend on the order within their group" [] independent
