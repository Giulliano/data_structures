module Main (main) where


main :: IO ()
main = 
    let number = (Right 5) :: Either String Int
    in print $ fmap (*2) number