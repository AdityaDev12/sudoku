module Generator where

import Board
import Solver
import Difficulty
import System.Random (randomRIO)

generateFullBoard :: IO Board
generateFullBoard = do
  result <- fillBoard emptyBoard
  case result of
    Just b  -> return b
    Nothing -> generateFullBoard

fillBoard :: Board -> IO (Maybe Board)
fillBoard board =
  case findEmpty board of
    Nothing -> return (Just board)
    Just (row, col) -> do
      vals <- shuffle [1..9]
      tryValues board row col vals

tryValues :: Board -> Row -> Col -> [Value] -> IO (Maybe Board)
tryValues _ _ _ [] = return Nothing
tryValues board row col (v:vs) =
  if isValidMove board row col v
    then do
      result <- fillBoard (setValue board row col v)
      case result of
        Just b  -> return (Just b)
        Nothing -> tryValues board row col vs
    else tryValues board row col vs

shuffle :: [a] -> IO [a]
shuffle [] = return []
shuffle xs = do
  i <- randomRIO (0, length xs - 1)
  let (a, b:bs) = splitAt i xs
  rest <- shuffle (a ++ bs)
  return (b : rest)

-- Pick a random removal count within the difficulty's range,
-- then attempt to remove that many cells while preserving uniqueness.
generatePuzzle :: Difficulty -> IO (Board, Board)
generatePuzzle diff = do
  full      <- generateFullBoard
  let (lo, hi) = cellsToRemove diff
  target    <- randomRIO (lo, hi)
  puzzle    <- removeCells target full
  return (puzzle, full)

removeCells :: Int -> Board -> IO Board
removeCells 0 board = return board
removeCells n board = do
  row <- randomRIO (0, 8)
  col <- randomRIO (0, 8)
  if board !! row !! col == 0
    then removeCells n board          -- already empty, retry
    else do
      let newBoard = setValue board row col 0
      if hasUniqueSolution newBoard
        then removeCells (n - 1) newBoard
        else removeCells n board      -- removal broke uniqueness, retry