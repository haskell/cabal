module Test.Utils.TempTestDir
  ( withTestDir
  , withTestDir'
  , removeDirectoryRecursiveHack
  ) where

import Distribution.Compat.Internal.TempFile (createTempDirectory)
import Distribution.Simple.Utils (TempFileOptions (..), defaultTempFileOptions, warn)
import Distribution.Verbosity

import Control.Concurrent (threadDelay)
import Control.Exception (throwIO, try)
import Control.Monad (unless, when)
import Control.Monad.Catch (MonadMask, bracket)
import Control.Monad.IO.Class

import qualified GHC.IO.Encoding as Encoding
import System.Directory
import System.FilePath ((</>))
import System.IO.Error
import qualified System.Info (os)
import Distribution.System

-- | Much like 'withTemporaryDirectory' but with a number of hacks to make
-- sure on windows that we can clean up the directory at the end.
withTestDir :: (MonadIO m, MonadMask m) => Verbosity -> String -> (FilePath -> m a) -> m a
withTestDir verbosity template action = withTestDir' verbosity defaultTempFileOptions template action

withTestDir' :: (MonadIO m, MonadMask m) => Verbosity -> TempFileOptions -> String -> (FilePath -> m a) -> m a
withTestDir' verbosity tempFileOpts template action = do
  supported <- supportsUnicodeCharacters
  let
    real_template =
      if supported
        then template ++ ['-', '文', '档']
        else template
  systmpdir <-
    -- MacOS returns /var/folders/... which is a symlink (/var -> /private/var),
    -- so the test-suite struggles to make the build cwd-agnostic in particular
    -- for the ShowBuildInfo tests. This canonicalizePath call makes it
    -- /private/var/folders/... which will work.
    liftIO $ canonicalizePath =<< getTemporaryDirectory
  bracket
    ( do
        tmpRelDir <- liftIO $ createTempDirectory systmpdir real_template
        return $ systmpdir </> tmpRelDir
    )
    ( liftIO
        -- This ensures that the temp files are not deleted at the end of the test.
        -- It replicates the behavior of @withTempDirectoryEx@.
        . unless (optKeepTempFiles tempFileOpts)
        -- This is the bit that helps with Windows deleting all files.
        . removeDirectoryRecursiveHack verbosity
    )
    action

-- | Check whether to include Unicode characters in temporary directory names.
-- Windows directory operations use UTF-16 paths regardless of GHC's
-- filesystem encoding.
supportsUnicodeCharacters :: MonadIO m => m Bool
supportsUnicodeCharacters
  | buildOS == Windows = pure True
  | otherwise = do
      enc <- liftIO Encoding.getFileSystemEncoding
      pure $
        Encoding.textEncodingName enc
          `elem` map
            Encoding.textEncodingName
            [ Encoding.utf8
            , Encoding.utf8_bom
            ]

-- | On Windows, file locks held by programs we run (in this case VCSs)
-- are not always released prior to completing process termination!
-- <https://msdn.microsoft.com/en-us/library/windows/desktop/aa365202.aspx>
-- This means we run into stale locks when trying to delete the test
-- directory. There is no sane way to wait on those locks being released,
-- we just have to wait, try again and hope.
--
-- In addition, on Windows a file that is not writable also cannot be deleted,
-- so we must try setting the permissions to readable before deleting files.
-- Some VCS tools on Windows create files with read-only attributes.
removeDirectoryRecursiveHack :: Verbosity -> FilePath -> IO ()
removeDirectoryRecursiveHack verbosity dir | isWindows = go 1
  where
    isWindows = System.Info.os == "mingw32"
    limit = 5

    go :: Int -> IO ()
    go n = do
      res <- try $ removePathForcibly dir
      case res of
        Left e
          -- wait a second and try again
          | isPermissionError e && n < limit -> do
              threadDelay 1000000
              go (n + 1)

          -- but if we hit the limit warn and fail.
          | isPermissionError e -> do
              warn verbosity $
                "Windows file locking hack: hit the retry limit "
                  ++ show limit
                  ++ " while trying to remove "
                  ++ dir
              throwIO e

          -- or it's a different error fail.
          | otherwise -> throwIO e
        Right () ->
          when (n > 1) $
            warn verbosity $
              "Windows file locking hack: had to try "
                ++ show n
                ++ " times to remove "
                ++ dir
removeDirectoryRecursiveHack _ dir = removePathForcibly dir
