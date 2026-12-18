{-# LANGUAGE DataKinds #-}

-- |
-- Module      :  Distribution.Simple.Program.ResponseFile
-- Copyright   :  (c) Sergey Vinokurov 2017
-- License     :  BSD3-style
--
-- Maintainer  :  cabal-devel@haskell.org
-- Created     :  23 July 2017
module Distribution.Simple.Program.ResponseFile
  ( withResponseFile
  , toolchainResponseFileEncoding
  ) where

import GHC.IO.Encoding (getFileSystemEncoding)
import System.IO (TextEncoding, hClose, hPutStr, hSetEncoding, utf8)
import Prelude ()

import Distribution.Compat.Prelude
import Distribution.Compiler (CompilerFlavor (GHC))
import Distribution.Simple.Compiler (Compiler, compilerCompatVersion)
import Distribution.Simple.Utils (TempFileOptions, debug, withTempFileEx)
import Distribution.System (OS (Windows), buildOS)
import Distribution.Utils.Path
import Distribution.Verbosity
import Distribution.Version (mkVersion)

-- | The encoding the @ar@ and @ld@ of a GHC toolchain read a response file in.
--
-- On Windows, the LLVM tools that GHC ships since 9.4 read UTF-8 whatever the
-- code page is, and the older GNU tools read the code page ('Nothing').
-- Elsewhere the tools take the bytes as they are, and the file system encoding
-- turns a file name back into those bytes.
toolchainResponseFileEncoding :: Compiler -> IO (Maybe TextEncoding)
toolchainResponseFileEncoding comp
  | buildOS /= Windows = Just <$> getFileSystemEncoding
  | compilerCompatVersion GHC comp >= Just (mkVersion [9, 4]) = pure (Just utf8)
  | otherwise = pure Nothing

withResponseFile
  :: Verbosity
  -> TempFileOptions
  -> String
  -- ^ Template for response file name.
  -> Maybe TextEncoding
  -- ^ Encoding to use for response file contents.
  -> [String]
  -- ^ Arguments to put into response file.
  -> (FilePath -> IO a)
  -> IO a
withResponseFile verbosity tmpFileOpts fileNameTemplate encoding arguments f =
  withTempFileEx tmpFileOpts fileNameTemplate $ \responsePath hf -> do
    let responseFileName = getSymbolicPath responsePath
    traverse_ (hSetEncoding hf) encoding
    let responseContents =
          unlines $
            map escapeResponseFileArg arguments
    hPutStr hf responseContents
    hClose hf
    debug verbosity $ responseFileName ++ " contents: <<<"
    debug verbosity responseContents
    debug verbosity $ ">>> " ++ responseFileName
    f responseFileName

-- Support a gcc-like response file syntax.  Each separate
-- argument and its possible parameter(s), will be separated in the
-- response file by an actual newline; all other whitespace,
-- single quotes, double quotes, and the character used for escaping
-- (backslash) are escaped.  The called program will need to do a similar
-- inverse operation to de-escape and re-constitute the argument list.
escapeResponseFileArg :: String -> String
escapeResponseFileArg = reverse . foldl' escape []
  where
    escape :: String -> Char -> String
    escape cs c =
      case c of
        '\\' -> c : '\\' : cs
        '\'' -> c : '\\' : cs
        '"' -> c : '\\' : cs
        _
          | isSpace c -> c : '\\' : cs
          | otherwise -> c : cs
