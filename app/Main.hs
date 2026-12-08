module Main (main) where
import System.Random

main :: IO ()
main = undefined

getRandomGridCell :: StdGen -> Grid -> ((Int, Int), StdGen)
getRandomGridCell gen grid = ((x, y), gen2)
    where
        gen1 = snd rand1
        x = fst rand1
        rand1 = randomR (0, length grid - 1) gen
        gen2 = snd rand2
        y = fst rand2
        rand2 = randomR (0, length grid - 1) gen1

paart :: String
paart = "PAART"

mkGrid :: Int -> Grid
mkGrid i = replicate i $ replicate i ' '

type Grid = [[Char]]

getCharFromGrid :: Grid -> Int -> Int -> Char
getCharFromGrid grid x y = (grid !! y) !! x

-- Horizontal Left-right & right-left | vertical up-down & down-up | left up to down (DIA) | Right up to down (DIA) | Left down to up (DIA) | Right down to up (DIA)
data Direction = HLR | HRL | VUD | VDU | DLUD | DRUD | DLDU | DRDU

paartAmount :: Int
paartAmount = 4

populatePaart :: Int -> Grid -> String -> Grid 
populatePaart amountLeft grid word = grid

-- proposedPlacingIsEmpty :: Grid -> 


-- blabla :: 
-- blabla = 

{-- algoritmes to try:

random point random direction en dat opslaan -> dan random fill met de rest -> dan check elke 1e letter, check elke neighbour en ga in die direction door tot er het woord is. 
Als je woord vind, reset de random filler characters and try again.

--}