module Main (main) where
import System.Random 
import Data.Tuple.HT (mapFst)
import Data.Maybe (isNothing)

paart :: String
paart = "PAART"

main :: IO ()
main = do 
    let wordToFind = paart
    let seed = 10 :: Int
    let gen = mkStdGen seed :: StdGen
    let gridSize = (10,10) :: (Int, Int)
    let wordAmount = 4 :: Int
    undefined

getRandomGridCell :: StdGen -> Grid -> ((Int, Int), StdGen)
getRandomGridCell gen grid = ((x, y), gen2)
    where
        gen1 = snd rand1
        x = fst rand1
        rand1 = randomR (0, length grid - 1) gen
        gen2 = snd rand2
        y = fst rand2
        rand2 = randomR (0, length grid - 1) gen1

getRandomDirection :: StdGen -> (Direction, StdGen)
getRandomDirection gen = mapFst toEnum $ randomR (0, maxNr) gen
    where
        maxNr = fromEnum (maxBound :: Direction)


mkGrid :: (Int, Int) -> Grid
mkGrid (i, j) = replicate i $ replicate j Nothing

type Grid = [[Maybe Char]]

getCharFromGrid :: Grid -> (Int, Int) -> Maybe Char
getCharFromGrid grid (x, y) = (grid !! y) !! x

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

-- dirToOffset :: Direction -> (Int, Int)


randomPlaceWordMaybe :: Grid -> String -> StdGen -> Maybe Grid
randomPlaceWordMaybe grid word gen | placementChecks grid word coordsList = Just $ randomPlaceWord grid word placementList
                                   | otherwise = Nothing
                                   where
                                    coordsList = [(x, y) | x <- fst placementList]
                                    placementList(x, y, c) = undefined
                                    

randomPlaceWord :: Grid -> String -> [(Int, Int, Char)] -> Grid
randomPlaceWord = undefined

placementChecks :: Grid -> String -> [(Int, Int)] -> Bool
placementChecks grid word coordsList = (isPlacementEmpty grid word coordsList) && isPlacementOutOfBounds grid word coordsList

generatePlacement :: Grid -> String -> (Int, Int) -> Direction -> [(Int, Int, Char)] 
generatePlacement grid word point dir = undefined 
    where
        sie = undefined

isPlacementOutOfBounds :: Grid -> String -> [(Int, Int)] -> Bool
isPlacementOutOfBounds grid word coordsList = True

isPlacementEmpty :: Grid -> String -> [(Int, Int)] -> Bool
isPlacementEmpty grid _ coordsList = foldr (f) True coordsList
    where f coords = (&&) $ charIsNothing grid coords

{-- algoritmes to try:

random point random direction en dat opslaan -> dan random fill met de rest -> dan check elke 1e letter, check elke neighbour en ga in die direction door tot er het woord is. 
Als je woord vind, reset de random filler characters and try again.

--}