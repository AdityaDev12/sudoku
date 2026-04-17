module Scores where

import Difficulty
import System.IO
import Control.Exception (catch, SomeException)

data ScoreEntry = ScoreEntry
  { playerName :: String
  , difficulty :: String
  , timeTaken  :: Int
  } deriving (Show, Read)

scoresFile :: FilePath
scoresFile = "scores.txt"

saveScore :: String -> Difficulty -> Int -> IO ()
saveScore name diff time = do
  let entry = ScoreEntry name (show diff) time
  appendFile scoresFile (show entry ++ "\n")

loadScores :: IO [ScoreEntry]
loadScores = do
  contents <- readFile scoresFile `catch` handleMissing
  let ls = lines contents
  return [ read l | l <- ls, not (null l) ]
  where
    handleMissing :: SomeException -> IO String
    handleMissing _ = return ""

formatTime :: Int -> String
formatTime secs =
  let m = secs `div` 60
      s = secs `mod` 60
  in (if m < 10 then "0" else "") ++ show m ++ ":" ++
     (if s < 10 then "0" else "") ++ show s