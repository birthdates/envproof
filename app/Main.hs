module Main (main) where

import EnvProof.Cli (runCli)
import System.Environment (getArgs)

main :: IO ()
main = getArgs >>= runCli
