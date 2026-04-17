module Board where

type Board = [[Int]]
type Row = Int
type Col = Int
type Value = Int

emptyBoard :: Board
emptyBoard = replicate 9 (replicate 9 0)

setValue :: Board -> Row -> Col -> Value -> Board
setValue board row col val =
  [ if r == row
      then [ if c == col then val else board !! r !! c | c <- [0..8] ]
      else board !! r
  | r <- [0..8] ]

isValidMove :: Board -> Row -> Col -> Value -> Bool
isValidMove board row col val =
  notInRow && notInCol && notInBox
  where
    notInRow = val `notElem` (board !! row)
    notInCol = val `notElem` [board !! r !! col | r <- [0..8]]
    boxRow   = (row `div` 3) * 3
    boxCol   = (col `div` 3) * 3
    notInBox = val `notElem` [ board !! r !! c
                              | r <- [boxRow..boxRow+2]
                              , c <- [boxCol..boxCol+2] ]

isComplete :: Board -> Bool
isComplete = all (all (/= 0))

isBoardValid :: Board -> Bool
isBoardValid board =
  all validGroup rows &&
  all validGroup cols &&
  all validGroup boxes
  where
    rows  = board
    cols  = [ [ board !! r !! c | r <- [0..8] ] | c <- [0..8] ]
    boxes = [ [ board !! (br+r) !! (bc+c) | r <- [0..2], c <- [0..2] ]
            | br <- [0,3,6], bc <- [0,3,6] ]
    validGroup g =
      let filled = filter (/= 0) g
      in length filled == length (filter (\x -> length (filter (==x) filled) == 1) filled)