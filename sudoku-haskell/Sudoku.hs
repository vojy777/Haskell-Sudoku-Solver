-- Sudoku.hs
module Main where

import Data.List ( (\\), nub, minimumBy, intercalate )
import Data.Ord (comparing)
import Data.Maybe (listToMaybe, isNothing, fromJust)
import System.Environment (getArgs)
import System.IO (readFile)

type Digit = Int
type Row = Int
type Col = Int
type Cell = (Row, Col)
type Grid = [[Digit]]  -- 9x9, 0 means empty

-- ---------- Utilities ----------
indices :: [Int]
indices = [0..8]

digits :: [Digit]
digits = [1..9]

get :: Grid -> Cell -> Digit
get g (r,c) = (g !! r) !! c

set :: Grid -> Cell -> Digit -> Grid
set g (r,c) v =
  let newRow row idx
        | idx == r  = setAt c v row
        | otherwise = row
  in zipWith newRow g indices
  where
    setAt i x xs = take i xs ++ [x] ++ drop (i+1) xs

rows :: Grid -> [[Digit]]
rows = id

cols :: Grid -> [[Digit]]
cols g = [[get g (r,c) | r <- indices] | c <- indices]

boxTopLeft :: Cell -> Cell
boxTopLeft (r,c) = (r - r `mod` 3, c - c `mod` 3)

boxCells :: Cell -> [Cell]
boxCells (r,c) =
  let (br, bc) = boxTopLeft (r,c)
  in [(br + dr, bc + dc) | dr <- [0..2], dc <- [0..2]]

rowCells :: Row -> [Cell]
rowCells r = [(r, c) | c <- indices]

colCells :: Col -> [Cell]
colCells c = [(r, c) | r <- indices]

emptyCells :: Grid -> [Cell]
emptyCells g = [(r,c) | r <- indices, c <- indices, get g (r,c) == 0]

usedInRow :: Grid -> Row -> [Digit]
usedInRow g r = filter (/=0) (g !! r)

usedInCol :: Grid -> Col -> [Digit]
usedInCol g c = filter (/=0) [get g (r,c) | r <- indices]

usedInBox :: Grid -> Cell -> [Digit]
usedInBox g cell = filter (/=0) [get g pos | pos <- boxCells cell]

candidates :: Grid -> Cell -> [Digit]
candidates g cell@(r,c) =
  let val = get g cell
  in if val /= 0
     then [val]
     else digits \\ nub (usedInRow g r ++ usedInCol g c ++ usedInBox g cell)

-- Search 
-- returns list of solutions
solveAll :: Grid -> [Grid]
solveAll g
  | null empties = [g]  -- solved
  | otherwise =
      let -- choose empty cell with minimum candidates 
          cellWithCands = [(cell, candidates g cell) | cell <- empties]
          -- filter out cells that have no candidates 
          viable = filter (not . null . snd) cellWithCands
      in if length viable < length cellWithCands
         then []  -- at least one empty cell had zero candidates 
         else
           let (bestCell, bestCands) = minimumBy (comparing (length . snd)) viable
           in concatMap (\d -> solveAll (set g bestCell d)) bestCands
  where empties = emptyCells g

-- convenience: return first solution
solve :: Grid -> Maybe Grid
solve g = listToMaybe (solveAll g)

-- Parsing/Pretty printing
parseGrid :: String -> Maybe Grid
parseGrid s =
  let ls = filter (not . null) $ map (take 9) $ lines s
  in if length ls /= 9 then Nothing
     else Just $ map (map charToDigit . take 9 . (++ repeat '.')) ls
  where
    charToDigit c
      | c `elem` "0." = 0
      | c >= '1' && c <= '9' = fromEnum c - fromEnum '0'
      | otherwise = 0

showGrid :: Grid -> String
showGrid g =
  let showRow r = intercalate " " [ if v == 0 then "." else show v | v <- r ]
      sep = replicate 21 '-'
      grouped = [ showRow (g !! r) | r <- [0..8] ]
    
      addSep block = block ++ [sep]
      withBoxes = concatMap addSep (chunksOf 3 grouped)
  in unlines (init withBoxes) 

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

-- Example
example :: Grid
example =
  -- 0 = empty. This example is a medium difficulty puzzle.
  map (map readDigit)
  [ "530070000"
  , "600195000"
  , "098000060"
  , "800060003"
  , "400803001"
  , "700020006"
  , "060000280"
  , "000419005"
  , "000080079"
  ]
  where
    readDigit ch = if ch == '0' then 0 else read [ch]

-- Main
main :: IO ()
main = do
  args <- getArgs
  content <- case args of
    (file:_) -> readFile file
    _        -> return (unlines (map unwords (map (map show) example))) 
  case parseGrid content of
    Nothing -> putStrLn "Failed to parse puzzle. Expect 9 lines with digits (1-9) or '.'/0 for blanks."
    Just g  -> do
      putStrLn "Input puzzle:"
      putStrLn $ showGrid g
      case solve g of
        Nothing -> putStrLn "No solution found."
        Just sol -> do
          putStrLn "Solution:"
          putStrLn $ showGrid sol
