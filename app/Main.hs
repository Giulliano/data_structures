module Main (main) where

import LinkedList ( LinkedList )

main :: IO ()
main = 
    let numbers = [1,2,3,4,5,6,7,8,9] :: LinkedList Int
    in print $ fmap (*2) numbers
