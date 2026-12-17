module Grid where
import Data.Map ( Map )
import System.Random
import qualified Data.Map as M
import Data.List
import Control.Lens
import Data.Maybe
import Prelude hiding (getChar)

data Grid = Grid (Int, Int) GridMap
type GridMap = Map (Int, Int) Char

bounds :: Grid -> (Int, Int)
bounds (Grid x _) = x

gridMap :: Grid -> GridMap
gridMap (Grid _ x) = x

empty :: (Int, Int) -> Grid
empty = (`Grid` M.empty)

--               (x  , y  ) (Map (x  , y  ) c)
instance Show Grid where
  show (Grid (x, y) m) = unlines $ Prelude.map (intersperse ' ') gridList
    where
        gridList = toList (replicate y $ replicate x '.') $ M.toList m

toList :: [[Char]] -> [((Int, Int), Char)] -> [[Char]]
toList gridList (((x, y), c):xs) = toList (gridList & element y . element x .~ c) xs
toList gridList [] = gridList

-- putStrLn $ intercalate "\n" $ replicate 5 $ intercalate " " $ replicate 5 "c"

getRandomCell :: Grid -> StdGen -> ((Int, Int), StdGen)
getRandomCell (Grid (maxX, maxY) _) gen = ((randX, randY), gen'')
    where
        (randX, gen') = randomR (0, maxX) gen
        (randY, gen'') = randomR (0, maxY) gen'

getChar :: Grid -> (Int, Int) -> Maybe Char
getChar (Grid _ m) coords = M.lookup coords m

charIsNothing :: Grid -> (Int, Int) -> Bool
charIsNothing grid coords = isNothing $ getChar grid coords

putRandomChars :: Grid -> String -> StdGen -> (Grid, StdGen)
putRandomChars grid@(Grid xy m) word gen = (Grid xy newGridMap, gen')
    where
        (newGridMap, gen') = putRandomChars' m word gen keysLeft
        keysLeft = getKeysLeft grid

putRandomChars' :: GridMap -> String -> StdGen -> [(Int, Int)] -> (GridMap, StdGen)
putRandomChars' gridMap word gen (xy:xys) = putRandomChars' (M.insert xy randomChar gridMap) word gen' xys
    where
        (randomChar, gen') = getRandomElement gen (nub word)
putRandomChars' gridMap _ gen [] = (gridMap, gen)

getRandomElement :: StdGen -> [a] -> (a, StdGen)
getRandomElement gen list = (list !! rand, gen')
    where
        n = length list
        (rand, gen') = randomR (0,(n-1)) gen

getKeysLeft :: Grid -> [(Int, Int)]
getKeysLeft (Grid (maxX, maxY) m) = M.keys $ M.difference allKeys m
    where
        allKeys = M.fromList [((j, k),' ') | j <- [0..maxX-1], k <- [0..maxY-1]]

-- placementchecks mag overlappen
placementChecks :: Grid -> [(Int, Int)] -> Bool
placementChecks grid coordsList = (isPlacementEmpty grid coordsList) && isPlacementInBounds (bounds grid) coordsList

isPlacementInBounds :: (Int, Int) -> [(Int, Int)] -> Bool
isPlacementInBounds (gridX, gridY) coordsList = maxX < gridX && maxY < gridY && minX >= 0 && minY >= 0
    where
        (maxX, maxY) = (maximum xList, maximum yList)
        (minX, minY) = (minimum xList, minimum yList)
        (xList, yList) = unzip coordsList

isPlacementEmpty :: Grid -> [(Int, Int)] -> Bool
isPlacementEmpty grid coordsList = Prelude.foldr f True coordsList
    where f coords = (&&) $ charIsNothing grid coords