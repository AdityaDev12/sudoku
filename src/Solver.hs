module Solver where

import Board

findEmpty :: Board -> Maybe (Row, Col)
findEmpty board =
  case [ (r, c) | r <- [0..8], c <- [0..8], board !! r !! c == 0 ] of
    []    -> Nothing
    (x:_) -> Just x

solveBoard :: Board -> Maybe Board
solveBoard board =
  case findEmpty board of
    Nothing -> Just board
    Just (row, col) ->
      let attempts  = [ solveBoard (setValue board row col val)
                      | val <- [1..9]
                      , isValidMove board row col val ]
          solutions = [ s | Just s <- attempts ]
      in case solutions of
           []    -> Nothing
           (s:_) -> Just s

hasUniqueSolution :: Board -> Bool
hasUniqueSolution board = countSolutions board 0 == 1

countSolutions :: Board -> Int -> Int
countSolutions board count
  | count > 1 = count
  | otherwise =
      case findEmpty board of
        Nothing -> count + 1
        Just (row, col) ->
          foldl (\acc val ->
            if acc > 1 then acc
            else if isValidMove board row col val
                 then countSolutions (setValue board row col val) acc
                 else acc
          ) count [1..9]

getHint :: Board -> Board -> Maybe (Row, Col, Value)
getHint puzzle solution =
  case [ (r, c, solution !! r !! c)
       | r <- [0..8], c <- [0..8]
       , puzzle !! r !! c == 0 ] of
    []    -> Nothing
    (x:_) -> Just x