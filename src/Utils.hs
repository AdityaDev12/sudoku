module Utils where

import Board

isOriginalCell :: Board -> Row -> Col -> Bool
isOriginalCell original row col = original !! row !! col /= 0