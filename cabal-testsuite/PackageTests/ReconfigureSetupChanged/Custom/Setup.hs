import Distribution.Simple
import Helper (helper)

main :: IO ()
main =
  defaultMainWithHooks
    simpleUserHooks
      { confHook = \pkg flags -> do
          putStrLn ("configuring with " ++ helper)
          confHook simpleUserHooks pkg flags
      }
