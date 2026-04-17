module Generator where

import Board
import Solver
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

removeCells :: Int -> Board -> IO Board
removeCells 0 board = return board
removeCells n board = do
  row <- randomRIO (0, 8)
  col <- randomRIO (0, 8)
  if board !! row !! col == 0
    then removeCells n board
    else do
      let newBoard = setValue board row col 0
      if hasUniqueSolution newBoard
        then removeCells (n - 1) newBoard
        else removeCells n board