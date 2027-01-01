{-# LANGUAGE PatternSynonyms #-}

module Distribution.Types.ComponentName
  ( ComponentName (.., CFLibName, CExeName, CTestName, CBenchName)
  , TargetName (..)
  , showComponentName
  , componentNameRaw
  , componentNameStanza
  , componentNameString
  ) where

import Distribution.Compat.Prelude
import Distribution.Parsec
import Distribution.Pretty
import Prelude ()

import Distribution.Types.LibraryName
import Distribution.Types.UnqualComponentName

import qualified Distribution.Compat.CharParsing as P
import qualified Text.PrettyPrint as Disp

-- Libraries live in a separate namespace, so must distinguish them from
-- the executable-like targets below.
data ComponentName
  = CLibName LibraryName
  | CForeignLibName UnqualComponentName
  | CTargetName TargetName
  deriving (Eq, Generic, Ord, Read, Show)

data TargetName
  = TargetExeName {toTargetName :: UnqualComponentName}
  | TargetTestName {toTargetName :: UnqualComponentName}
  | TargetBenchName {toTargetName :: UnqualComponentName}
  deriving (Eq, Generic, Ord, Read, Show)

pattern CFLibName :: UnqualComponentName -> ComponentName
pattern CFLibName n = CForeignLibName n

pattern CExeName :: UnqualComponentName -> ComponentName
pattern CExeName n = CTargetName (TargetExeName n)

pattern CTestName :: UnqualComponentName -> ComponentName
pattern CTestName n = CTargetName (TargetTestName n)

pattern CBenchName :: UnqualComponentName -> ComponentName
pattern CBenchName n = CTargetName (TargetBenchName n)

{-# COMPLETE CLibName, CFLibName, CExeName, CTestName, CBenchName #-}

instance Binary TargetName
instance Structured TargetName

instance Binary ComponentName
instance Structured ComponentName

-- Build-target-ish syntax
instance Pretty ComponentName where
  pretty (CLibName lib) = prettyLibraryNameComponent lib
  pretty (CForeignLibName str) = Disp.text "flib:" <<>> pretty str
  pretty (CTargetName (TargetExeName str)) = Disp.text "exe:" <<>> pretty str
  pretty (CTargetName (TargetTestName str)) = Disp.text "test:" <<>> pretty str
  pretty (CTargetName (TargetBenchName str)) = Disp.text "bench:" <<>> pretty str

instance Parsec ComponentName where
  -- note: this works as lib/flib/... all start with different character!
  parsec = parseComposite <|> parseLib
    where
      parseLib = CLibName <$> parsecLibraryNameComponent
      parseComposite = do
        ctor <-
          P.choice
            [ P.string "flib:" >> return CFLibName
            , P.string "exe:" >> return CExeName
            , P.string "bench:" >> return CBenchName
            , P.string "test:" >> return CTestName
            ]
        ctor <$> parsec

showComponentName :: ComponentName -> String
showComponentName (CLibName lib) = showLibraryName lib
showComponentName (CForeignLibName name) = "foreign library '" ++ prettyShow name ++ "'"
showComponentName (CTargetName (TargetExeName name)) = "executable '" ++ prettyShow name ++ "'"
showComponentName (CTargetName (TargetTestName name)) = "test suite '" ++ prettyShow name ++ "'"
showComponentName (CTargetName (TargetBenchName name)) = "benchmark '" ++ prettyShow name ++ "'"

componentNameRaw :: ComponentName -> String
componentNameRaw l@(CLibName _) = showComponentName l
componentNameRaw (CForeignLibName name) = prettyShow name
componentNameRaw (CTargetName t) = prettyShow (toTargetName t)

componentNameStanza :: ComponentName -> String
componentNameStanza (CLibName lib) = libraryNameStanza lib
componentNameStanza (CForeignLibName name) = "foreign-library " ++ prettyShow name
componentNameStanza (CTargetName (TargetExeName name)) = "executable " ++ prettyShow name
componentNameStanza (CTargetName (TargetTestName name)) = "test-suite " ++ prettyShow name
componentNameStanza (CTargetName (TargetBenchName name)) = "benchmark " ++ prettyShow name

-- | This gets the underlying unqualified component name. In fact, it is
-- guaranteed to uniquely identify a component, returning
-- @Nothing@ if the 'ComponentName' was for the public
-- library.
componentNameString :: ComponentName -> Maybe UnqualComponentName
componentNameString (CLibName lib) = libraryNameString lib
componentNameString (CForeignLibName name) = Just name
componentNameString (CTargetName t) = Just (toTargetName t)
