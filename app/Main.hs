{-# LANGUAGE InstanceSigs #-}
module Main (main) where
import System.Random 
import Data.Tuple.HT (mapFst, fst3, snd3)
import Data.Maybe (isNothing, isJust, fromJust)
import Data.Map as M
import Debug.Trace (trace)
import Data.String
import Data.Char (toUpper)
import Control.Lens

main :: IO ()
main = do 
    let word = "paart" -- <- getLine
    let wordUpper = Prelude.map toUpper word
    let seed = 10 :: Int
    let gen = mkStdGen seed :: StdGen
    let gridSize = (10,10) :: (Int, Int)
    let wordAmount = 4 :: Int
    let grid = mkGrid gridSize
    let validPlacement = getValidPlacement grid wordUpper gen
    let newGrid = placeWord grid $ fst validPlacement
    putStrLn $ show newGrid
    

--               (x  , y  ) (Map (x  , y  ) c)
data Grid = Grid (Int, Int) (Map (Int, Int) Char)
instance Show Grid where
  show :: Grid -> String
  show (Grid (x, y) m) = undefined
    where
        filledList = undefined
        

gridToList :: Grid -> [[Char]]
gridToList (Grid (x,y) m) = undefined
    where
        emptyList = replicate y $ replicate x ' '

f :: [[Char]] -> [((Int, Int), Char)] -> [[Char]]
f gridList (((x, y), c):xs) = f (gridList & element x . element y .~ c) xs
f gridList [] = gridList



-- Source - https://stackoverflow.com/a/16075801
-- Posted by Davorak, modified by community. See post 'Timeline' for change history
-- Retrieved 2026-12-10, License - CC BY-SA 4.0

heifao :: [[Int]]
heifao = [[1,2,3],[4,5,6]] & element 0 . element 1 .~ 9
-- [[1,9,3],[4,5,6]]

        -- putStrLn $ intercalate "\n" $ replicate 5 $ intercalate " " $ replicate 5 "c"

getRandomGridCell :: StdGen -> Grid -> ((Int, Int), StdGen)
getRandomGridCell gen (Grid (maxX, maxY) _) = ((randX, randY), gen'')
    where
        (randX, gen') = randomR (0, maxX) gen
        (randY, gen'') = randomR (0, maxY) gen'

getRandomDirection :: StdGen -> (Direction, StdGen)
getRandomDirection gen = mapFst toEnum $ randomR (0, maxNr) gen
    where
        maxNr = fromEnum (maxBound :: Direction)


mkGrid :: (Int, Int) -> Grid
mkGrid gridSize = Grid gridSize $ M.empty

getCharFromGrid :: Grid -> (Int, Int) -> Maybe Char
getCharFromGrid (Grid _ m) coords = M.lookup coords m

charIsNothing :: Grid -> (Int, Int) -> Bool
charIsNothing grid coords = isNothing $ getCharFromGrid grid coords

-- Horizontal Left-right & right-left | vertical up-down & down-up | left up to down (DIA) | Right up to down (DIA) | Left down to up (DIA) | Right down to up (DIA)
data Direction = DLDU | VDU | DRDU | HLR | DRUD | VUD | DLUD | HRL deriving (Enum, Bounded, Show)
-- DirEnum     =  0   |  1  |   2  |  3  |   4  |  5  |  6   |  7     
-- DirOffset   = -1+1 | 0+1 
{--
|0|1|2|
|7|x|3|
|6|5|4|
--}

-- check pls of offset goed is
-- DU = offsetY +1 | UD = offsetY -1 | LR = offsetX +1 | RL = offsetX -1
dirToOffset :: Direction -> (Int, Int)
dirToOffset dir = case dir of
            DLDU -> (-1,1)
            VDU  -> (0,1)
            DRDU -> (1,1)
            HLR  -> (1,0)
            DRUD -> (1,-1)
            VUD  -> (0,-1)
            DLUD -> (-1,-1)
            HRL  -> (-1,0)

randomPlaceNTimes :: Int -> Grid -> String -> StdGen -> (Maybe Grid, StdGen)
randomPlaceNTimes n grid word gen | isJust grid' = randomPlaceNTimes (n-1) (fromJust grid') word gen'
                                  | otherwise = randomPlaceNTimes n grid word gen
            where
                (grid', gen') = randomPlaceWordMaybe grid word gen
randomPlaceNTimes 0 grid _ gen = (Just grid, gen)

randomPlaceWordMaybe :: Grid -> String -> StdGen -> (Maybe Grid, StdGen)
randomPlaceWordMaybe grid word gen | placementChecks grid coordsList = (Just $ placeWord grid placementList, gen')
                                   | otherwise = (Nothing, gen')
                                   where
                                    coordsList = scrapThirdInTriple placementList
                                    (placementList, gen') = generatePlacement grid word gen

scrapThirdInTriple :: [(a, b, c)] -> [(a, b)]
scrapThirdInTriple = Prelude.map (\(a,b,_) -> (a,b))

-- checks have been done, actual placing
placeWord :: Grid -> [(Int, Int, Char)] -> Grid
placeWord (Grid xy orgM) charList = Grid xy newM
    where
        newM = Prelude.foldr insertChar orgM charList :: Map (Int, Int) Char
        insertChar (x, y, c) m = M.insert (x, y) c m `M.union` m
        
getValidPlacement :: Grid -> String -> StdGen -> ([(Int, Int, Char)], StdGen)
getValidPlacement grid word gen = until p f $ generatePlacement grid word gen 
    where
        p = placementChecks grid . scrapThirdInTriple . fst
        f = generatePlacement grid word . snd

placementChecks :: Grid -> [(Int, Int)] -> Bool
placementChecks grid coordsList = (isPlacementEmpty grid coordsList) && isPlacementInBounds grid coordsList

generatePlacement :: Grid -> String -> StdGen -> ([(Int, Int, Char)], StdGen)
generatePlacement grid word gen = (putLettersUsingOffset word coords offset, gen'')
    where
        (coords, gen')      = getRandomGridCell gen grid
        (offset, gen'')     = mapFst dirToOffset $ getRandomDirection gen'

putLettersUsingOffset :: String -> (Int, Int) -> (Int, Int) -> [(Int, Int, Char)]
putLettersUsingOffset (c:cs) (x, y) offset@(offX, offY) = (x, y, c) : putLettersUsingOffset cs (x+offX, y+offY) offset
putLettersUsingOffset [] _ _ = []

isPlacementInBounds :: Grid -> [(Int, Int)] -> Bool
isPlacementInBounds (Grid (gridX, gridY) _) coordsList = maxX < gridX && maxY < gridY && minX >= 0 && minY >= 0
    where
        (maxX, maxY) = (maximum xList, maximum yList)
        (minX, minY) = (minimum xList, minimum yList)
        (xList, yList) = unzip coordsList

isPlacementEmpty :: Grid -> [(Int, Int)] -> Bool
isPlacementEmpty grid coordsList = Prelude.foldr f True coordsList
    where f coords = (&&) $ charIsNothing grid coords

{-- algoritmes to try:

random point random direction en dat opslaan -> dan random fill met de rest -> dan check elke 1e letter, check elke neighbour en ga in die direction door tot er het woord is. 
Als je woord vind, reset de random filler characters and try again.

--}