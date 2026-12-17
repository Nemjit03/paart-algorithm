{-# LANGUAGE InstanceSigs #-}
module Main (main) where
import Grid (Grid (Grid), GridMap)
import qualified Grid as G
import Direction (Direction)
import qualified Direction as D
import Extra()
import System.Random
import Data.Tuple.HT
import Data.Map (Map)
import qualified Data.Map as M
import Data.Char
import ChronologicalBacktracking

main :: IO ()
main = do 
    let word = "paart" -- <- getLine      WORD SHOULD NOT BE LESS THAN 3 CHARS
    let wordUpper = Prelude.map toUpper word 
    let seed = 82354 :: Int
    let gen = mkStdGen seed :: StdGen
    let gridSize = (15,15) :: (Int, Int)
    let wordAmount = 6 :: Int
    let grid = mkGrid gridSize
    let (populatedGrid, ptDirMap, gen') = randomPlaceNTimes wordAmount grid wordUpper gen M.empty
    let filledGrid@(Grid _ m) = fst $ G.putRandomChars populatedGrid wordUpper gen'
    let filteredWordsAroundLetters = M.filter id $ hasAnyWordsAroundLetters filledGrid wordUpper $ getFirstLetterKeys wordUpper m
    let f (_, _, mm) r = M.union mm r
    
    putStrLn "getOptionsFromCell"
    putStrLn $ show $ getOptionsFromCell filledGrid (9,0) wordUpper
    putStrLn "\n"
    putStrLn $ show $ Grid gridSize $ foldr f M.empty $ removeImpossibleFromOptions gridSize $ getOptionsFromCell filledGrid (9,4) wordUpper

    -- putStrLn "\n\nHier de per ongelukke woorden:"
    -- putStrLn $ show $ M.difference filteredWordsAroundLetters ptDirMap
    -- putStrLn "\nHier de geplaatste woorden:"
    -- putStrLn $ show ptDirMap
    -- putStrLn "\n\n\n\n\n\n\n"
    -- putStrLn $ show $ filledGrid
    -- check if populated grid are the only chars which are a 

type PtDirMap = Map ((Int, Int), Direction) Bool

testGrid :: Grid
testGrid = Grid (10,10) $ M.fromList [((0,0),'c'), ((4,2),'g')]

mkGrid :: (Int, Int) -> Grid
mkGrid gridSize = Grid gridSize $ M.empty

randomPlaceNTimes :: Int -> Grid -> String -> StdGen -> PtDirMap -> (Grid, PtDirMap, StdGen)
randomPlaceNTimes n grid word gen ptDirMap | n > 0  = randomPlaceNTimes (n-1) newGrid word gen' ptDirMap'
                                           | otherwise = (grid, ptDirMap, gen)
                where
                    (placement, ptDirMap', gen') = getValidPlacement grid word gen ptDirMap
                    newGrid       = placeWord grid placement

scrapThirdInTriple :: [(a, b, c)] -> [(a, b)]
scrapThirdInTriple = Prelude.map (\(a,b,_) -> (a,b))

-- checks have been done, actual placing
placeWord :: Grid -> [(Int, Int, Char)] -> Grid
placeWord (Grid xy orgM) charList = Grid xy newM
    where
        newM = Prelude.foldr insertChar orgM charList :: Map (Int, Int) Char
        insertChar (x, y, c) m = M.insert (x, y) c m `M.union` m
        
getValidPlacement :: Grid -> String -> StdGen -> PtDirMap -> ([(Int, Int, Char)], PtDirMap, StdGen)
getValidPlacement grid word gen ptDirMap = (coordsChars, M.union ptDirMap ptDirMap', gen') 
    where
        (coordsChars, ptDirMap', gen') = until p f $ generatePlacement grid word gen 
        p = G.placementChecks grid . scrapThirdInTriple . fst3
        f = generatePlacement grid word . thd3

generatePlacement :: Grid -> String -> StdGen -> ([(Int, Int, Char)], PtDirMap, StdGen)
generatePlacement grid word gen = (putLettersUsingOffset word coords (D.toOffset dir), ptdirmap, gen'')
    where
        ptdirmap          = M.singleton (coords, dir) True
        (coords, gen')    = G.getRandomCell grid gen
        (dir, gen'')      = D.getRandom gen'

putLettersUsingOffset :: String -> (Int, Int) -> (Int, Int) -> [(Int, Int, Char)]
putLettersUsingOffset (c:cs) (x, y) offset@(offX, offY) = (x, y, c) : putLettersUsingOffset cs (x+offX, y+offY) offset
putLettersUsingOffset [] _ _ = []
        
getFirstLetterKeys :: String -> GridMap -> [(Int, Int)]
getFirstLetterKeys string = M.keys . M.filter (== string !! 0) 

-- foreach letter in firstLetters -> do checkAllWordsAroundLetter
hasAnyWordsAroundLetters :: Grid -> String -> [(Int, Int)] -> PtDirMap
hasAnyWordsAroundLetters grid word = Prelude.foldr f M.empty
    where
        f letter m = hasAnyWordsAroundLetter grid word letter `M.union` m

hasAnyWordsAroundLetter :: Grid -> String -> (Int, Int) -> PtDirMap
hasAnyWordsAroundLetter grid word pt = Prelude.foldr f M.empty D.directions
    where
        f dir = M.insert (pt, dir) $ isWord grid (D.toOffset dir) pt word

isWord :: Grid -> (Int, Int) -> (Int, Int) -> String -> Bool
isWord grid@(Grid _ m) offset pt (c:cs) = M.lookup pt m == Just c && isWord grid offset newPt cs
    where
        newPt = pt + offset
isWord _ _ _ [] = True

{--

random point random direction en dat opslaan -> dan random fill met de rest -> dan check elke 1e letter, check elke neighbour en ga in die direction door tot er het woord is. 
Als je woord vind, reset de random filler characters and try again.

--}