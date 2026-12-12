{-# LANGUAGE ForeignFunctionInterface #-}

module Main (main) where

foreign import ccall "foo.h foo" fooC :: Int -> Int
foreign import ccall "foo.hxx foo_cxx" fooCxx :: Int -> Int

main :: IO ()
main = do
  print $ fooC 0 + fooCxx 10
