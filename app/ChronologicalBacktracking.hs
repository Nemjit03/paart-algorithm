module ChronologicalBacktracking where
import Data.List 
import Data.Maybe
import Grid
import Point
import Direction
import qualified Data.Map as M

cellIsViolating grid word pt = undefined


getViolation grid word pt dir = undefined

getNeighbours :: String -> Char -> [(String, String)]
getNeighbours word char = ifeoja
    where
        ifeoja = map (\x -> (take (x) word, drop (x+1) word)) ind
        ind = elemIndices char word


removeImpossibleFromOptions :: (Int, Int) -> [(Point, Direction, GridMap)] -> [(Point, Direction, GridMap)]
removeImpossibleFromOptions b = filter (\(_, _, m) -> isPlacementInBounds b $ M.keys m)

-- checkIfCellIsWord :: Grid -> Point -> String -> PtDirMap
getOptionsFromCell :: Grid -> Point -> String -> [(Point, Direction, GridMap)]
getOptionsFromCell (Grid _ m) pt word = map mapOnAllOptions [(x,y) | x <- neighbours, y <- bidirections]
    where 
        bidirections = map (\dir -> (opposite dir, dir)) directions
        neighbours = getNeighbours word $ fromJust $ M.lookup pt m
        mapOnAllOptions ((fstPart, sndPart ), (oppDir, dir)) = (pt, dir, f fstPart pt (toOffset oppDir) `M.union` f sndPart pt (toOffset dir))
        f :: String -> Point -> (Int, Int) -> GridMap
        f (c:cs) point offset = M.insert (point + offset) c $ f cs (point + offset) offset
        f [] _ _ = M.empty

{--
COPY FROM MAIN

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
--}