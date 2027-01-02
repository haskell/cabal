import Test.Cabal.Prelude

-- With ghc-shared-options the dynamic way is compiled on its own, and a
-- change of its interface alone builds q (#12844).
main = cabalTest . recordMode DoNotRecord $ do
  skipIfNoSharedLibraries
  let writeP ty =
        writeSourceFile "p/P.hs" . unlines $
          [ "{-# LANGUAGE CPP #-}"
          , "module P where"
          , "#ifdef DYN"
          , "p :: " ++ ty
          , "#else"
          , "p :: Int"
          , "#endif"
          , "p = 1"
          ]
  writeP "Int"
  cabal "v2-build" ["all"]

  delay
  writeP "Integer"
  cabal' "v2-build" ["all"] >>= assertOutputContains "Building library for q-1.0"
