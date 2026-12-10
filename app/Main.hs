module Main (main) where

import Args (cliOptParser)
import Domain.Error (printErrorMessage)
import Env (populateEnv)
import Execute (execCommand)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Options.Applicative (execParser)

main :: IO ()
main = do
  -- Explicitly setting locale prevents the Windows app from simply crashing
  -- and burning when it encounters Unicode :')
  setLocaleEncoding utf8
  command <- execParser cliOptParser
  env <- populateEnv
  result <- execCommand env command
  case result of
    Left e -> printErrorMessage e
    Right _ -> return ()
