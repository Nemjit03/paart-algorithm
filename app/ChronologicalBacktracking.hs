module ChronologicalBacktracking where
import Data.List ( elemIndices, (!?) )
import Data.Maybe ( catMaybes, isJust, fromJust, mapMaybe )
import Data.Map (fromList, Map)
import Grid
import Point

cellIsViolating grid word pt = undefined


getViolation grid word pt dir = undefined

getNeighbours :: String -> Char -> [(String, String)]
getNeighbours word char = ifeoja
    where
        ifeoja = map (\x -> (take (x) word, drop (x+1) word)) ind
        ind = elemIndices char word

checkIfCellIsWord :: Grid -> Point -> String -> PtDirMap
checkIfCellIsWord grid pt word = undefined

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