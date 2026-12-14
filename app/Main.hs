{-# LANGUAGE InstanceSigs #-}
module Main (main) where
import Grid (Grid (Grid))
import qualified Grid as G
import qualified Direction as D
import System.Random 
import Data.Tuple.HT (mapFst)
import Data.Maybe (isNothing)
import Data.Map as M
import Debug.Trace (trace)
import Data.Char (toUpper)

main :: IO ()
main = do 
    let word = "cow" -- <- getLine
    let wordUpper = Prelude.map toUpper word
    let seed = 82354 :: Int
    let gen = mkStdGen seed :: StdGen
    let gridSize = (10,10) :: (Int, Int)
    let wordAmount = 4 :: Int
    let grid = mkGrid gridSize
    let (populatedGrid, gen') = randomPlaceNTimes wordAmount grid wordUpper gen 
    putStrLn $ show $ fst $ G.putRandomChars populatedGrid wordUpper gen'
    
testGrid :: Grid
testGrid = Grid (10,10) $ M.fromList [((0,0),'c'), ((4,2),'g')]

repeatGetOnePlacment :: Grid -> IO ()
repeatGetOnePlacment grid = f [0..]
    where
        f (x:xs) = do 
            let grid' = placeWord grid $ fst $ getValidPlacement grid "PAART" $ mkStdGen $ x
            let grid'' = placeWord grid' $ fst $ getValidPlacement grid' "PAART" $ mkStdGen $ x
            putStrLn $ show grid''
            f xs
        f [] = return ()


mkGrid :: (Int, Int) -> Grid
mkGrid gridSize = Grid gridSize $ M.empty

charIsNothing :: Grid -> (Int, Int) -> Bool
charIsNothing grid coords = isNothing $ G.getChar grid coords

randomPlaceNTimes :: Int -> Grid -> String -> StdGen -> (Grid, StdGen)
randomPlaceNTimes n grid word gen | n > 0  = randomPlaceNTimes (n-1) newGrid word gen'
                                  | otherwise = (grid, gen)
                where
                    (placement, gen') = getValidPlacement grid word gen
                    newGrid       = placeWord grid placement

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

-- placementchecks mag overlappen dus moet Grid -> Grid -> Bool
placementChecks :: Grid -> [(Int, Int)] -> Bool
placementChecks grid coordsList = (isPlacementEmpty grid coordsList) && isPlacementInBounds grid coordsList

generatePlacement :: Grid -> String -> StdGen -> ([(Int, Int, Char)], StdGen)
generatePlacement grid word gen = (putLettersUsingOffset word coords offset, gen'')
    where
        (coords, gen')      = G.getRandomCell grid gen
        (offset, gen'')     = mapFst D.dirToOffset $ D.getRandom gen'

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