module Board where

import Brick
import Brick.Widgets.Border
import Brick.Widgets.Border.Style

type Board = [[Int]]
type Row   = Int
type Col   = Int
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

-- ─────────────────────────────────────────────────────────────────────────────
-- Grid drawing
--
-- Each cell is rendered by the caller as a 3-character-wide widget (" N ").
-- cellW tracks that width so the horizontal separator is computed dynamically
-- rather than being a hard-coded string.
-- ─────────────────────────────────────────────────────────────────────────────

-- | Width of each cell widget in characters (must match what callers render).
cellW :: Int
cellW = 3   -- " N " → 3 chars

-- | Build the ─── block separator between 3×3 boxes.
--   Layout: [cellW * 3] ┼ [cellW * 3] ┼ [cellW * 3]
--   The vertical box dividers add 1 char on each side of ┼.
hSep :: Widget n
hSep =
  let seg  = replicate (cellW * 3) '─'        -- segment for one 3-cell block
      line = seg ++ "┼" ++ seg ++ "┼" ++ seg
  in str line

-- | Draw the 9×9 board using a caller-supplied cell renderer.
drawBoardGrid :: (Row -> Col -> Widget n) -> Widget n
drawBoardGrid cell =
  withBorderStyle unicodeRounded $ border $
    vBox $ concatMap rowWithSep [0..8]
  where
    rowWithSep r = drawRow r : [ hSep | r `elem` [2, 5] ]

    drawRow r =
      hBox
        [ if c `elem` [3, 6]
            then str "│" <+> cell r c
            else cell r c
        | c <- [0..8]
        ]