module Main (main) where

import Option (Option(..))

main :: IO ()
main = 
    let number = Some (5 :: Int)
    in print $ fmap (*2) number