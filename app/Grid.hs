module Grid where
import Data.Map ( Map )
import System.Random
import qualified Data.Map as M
import Data.List
import Control.Lens

data Grid = Grid (Int, Int) (Map (Int, Int) Char)

empty :: (Int, Int) -> Grid
empty = (`Grid` M.empty)

--               (x  , y  ) (Map (x  , y  ) c)
instance Show Grid where
  show (Grid (x, y) m) = unlines $ Prelude.map (intersperse ' ') gridList
    where
        gridList = toList (replicate y $ replicate x '.') $ M.toList m

toList :: [[Char]] -> [((Int, Int), Char)] -> [[Char]]
toList gridList (((x, y), c):xs) = toList (gridList & element x . element y .~ c) xs
toList gridList [] = gridList

-- putStrLn $ intercalate "\n" $ replicate 5 $ intercalate " " $ replicate 5 "c"

getRandomCell :: Grid -> StdGen -> ((Int, Int), StdGen)
getRandomCell (Grid (maxX, maxY) _) gen = ((randX, randY), gen'')
    where
        (randX, gen') = randomR (0, maxX) gen
        (randY, gen'') = randomR (0, maxY) gen'

getChar :: Grid -> (Int, Int) -> Maybe Char
getChar (Grid _ m) coords = M.lookup coords m


putRandomChars :: Grid -> String -> StdGen -> Grid
putRandomChars grid@(Grid (x,y) m) word gen = undefined
    where
        keysLeft = getKeysLeft grid

putRandomChars' :: String -> StdGen -> [(Int, Int)] -> Grid
putRandomChars' word gen (x:xs) = undefined
putRandomChars' word gen [] = undefined

getKeysLeft :: Grid -> [(Int, Int)]
getKeysLeft (Grid (x, y) m) = M.keys $ M.difference allKeys m
    where
        allKeys = M.fromList $ map (\i -> (i,'-')) [(j, k) | j <- [0..x-1], k <- [0..y-1]]