module Main (main) where

import System.Environment (getArgs)

import Owl.Interface.Tui (runTui)


main :: IO ()
main = getArgs >>= runTui
