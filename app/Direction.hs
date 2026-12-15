module Direction where
import System.Random (StdGen, Random (randomR))
import Data.Tuple.HT (mapFst)
import Control.Lens
import Data.List
import Extra()

-- Horizontal Left-right & right-left | vertical up-down & down-up | left up to down (DIA) | Right up to down (DIA) | Left down to up (DIA) | Right down to up (DIA)
data Direction = DLDU | VDU | DRDU | HLR | DRUD | VUD | DLUD | HRL deriving (Enum, Bounded, Show, Ord, Eq)
-- DirEnum     =  0   |  1  |   2  |  3  |   4  |  5  |  6   |  7     
-- DirOffset   = -1+1 | 0+1 
{--
|0|1|2|
|7|x|3|
|6|5|4|
--}

showDirs = unlines $ map unwords gridList
    where
        gridList = toList (replicate 3 $ replicate 3 ".") $ map (\x -> ((1,1) + toOffset x,show x)) directions

toList :: [[String]] -> [((Int, Int), String)] -> [[String]]
toList gridList (((x, y), c):xs) = toList (gridList & element y . element x .~ c) xs
toList gridList [] = gridList

opposite :: Direction -> Direction
opposite dir = case dir of
            DLDU -> DRUD 
            VDU  -> VUD
            DRDU -> DLUD
            HLR  -> HRL
            DRUD -> DLDU
            VUD  -> VDU
            DLUD -> DRDU
            HRL  -> HLR

-- check pls of offset goed is
-- DU = offsetY +1 | UD = offsetY -1 | LR = offsetX +1 | RL = offsetX -1
toOffset :: Direction -> (Int, Int)
toOffset dir = case dir of
            DLUD -> (-1,1)
            VUD  -> (0,1)
            DRUD -> (1,1)
            HRL  -> (1,0)
            DRDU -> (1,-1)
            VDU  -> (0,-1)
            DLDU -> (-1,-1)
            HLR  -> (-1,0)

fromOffset :: (Int, Int) -> Maybe Direction
fromOffset offset = case offset of
            (-1,1)  -> Just DLUD
            (0,1)   -> Just VUD
            (1,1)   -> Just DRUD
            (1,0)   -> Just HRL
            (1,-1)  -> Just DRDU
            (0,-1)  -> Just VDU
            (-1,-1) -> Just DLDU
            (-1,0)  -> Just HLR
            _       -> Nothing

getRandom :: StdGen -> (Direction, StdGen)
getRandom gen = mapFst toEnum $ randomR (0, maxNr) gen
    where
        maxNr = fromEnum (maxBound :: Direction)

directions :: [Direction]
directions = enumFromTo minBound maxBound