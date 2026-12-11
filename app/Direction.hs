module Direction where
import System.Random (StdGen, Random (randomR))
import Data.Tuple.HT (mapFst)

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

getRandom :: StdGen -> (Direction, StdGen)
getRandom gen = mapFst toEnum $ randomR (0, maxNr) gen
    where
        maxNr = fromEnum (maxBound :: Direction)