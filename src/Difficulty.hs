module Difficulty where

import Board
import Generator

data Difficulty = Easy | Medium | Hard deriving (Show, Eq, Ord)

cellsToRemove :: Difficulty -> Int
cellsToRemove Easy   = 30
cellsToRemove Medium = 45
cellsToRemove Hard   = 55

generatePuzzle :: Difficulty -> IO (Board, Board)
generatePuzzle diff = do
  full   <- generateFullBoard
  puzzle <- removeCells (cellsToRemove diff) full
  return (puzzle, full)