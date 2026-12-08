{-# LANGUAGE CPP #-}

module Main where

#if !defined(SUPPORT_SSE) && !defined(__HLINT__)
#error "Necessary SUPPORT_SSE define set in cabal file didn't reach the Haskell source"
#endif

main :: IO ()
main = do
  putStrLn "The secret is 11"
