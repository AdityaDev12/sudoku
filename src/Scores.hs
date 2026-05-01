module Scores where

import Difficulty
import Control.Exception (catch, SomeException)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (formatTime, defaultTimeLocale)

data ScoreEntry = ScoreEntry
  { playerName   :: String
  , difficulty   :: String   -- stored as the Show label, e.g. "Hard"
  , timeTaken    :: Int      -- seconds
  , mistakesMade :: Int
  , date         :: String
  , baseScore    :: Int      -- raw time-based score before multiplier
  , finalScore   :: Int      -- baseScore * difficultyMultiplier, rounded
  } deriving (Show, Read)

scoresFile :: FilePath
scoresFile = "scores.txt"

-- Base score = 10000 / (seconds + 1), penalised 50 pts per mistake.
-- Final score applies the difficulty multiplier.
computeScore :: Difficulty -> Int -> Int -> Int
computeScore diff secs mistakes =
  let base = max 0 (10000 `div` (secs + 1) - mistakes * 50)
      mult = difficultyMultiplier diff
  in round (fromIntegral base * mult)

saveScore :: String -> Difficulty -> Int -> Int -> IO ()
saveScore name diff secs mistakes = do
  now <- getCurrentTime
  let dateStr = formatTime defaultTimeLocale "%Y-%m-%d" now
      base    = max 0 (10000 `div` (secs + 1) - mistakes * 50)
      final   = computeScore diff secs mistakes
      entry   = ScoreEntry
                  { playerName   = name
                  , difficulty   = show diff
                  , timeTaken    = secs
                  , mistakesMade = mistakes
                  , date         = dateStr
                  , baseScore    = base
                  , finalScore   = final
                  }
  appendFile scoresFile (show entry ++ "\n")

loadScores :: IO [ScoreEntry]
loadScores = do
  contents <- readFile scoresFile `catch` handleMissing
  let ls = lines contents
  return [ e | l <- ls, [(e, "")] <- [reads l] ]
  where
    handleMissing :: SomeException -> IO String
    handleMissing _ = return ""

-- Render a single leaderboard row
formatScore :: ScoreEntry -> String
formatScore e =
  playerName e
    ++ " | " ++ difficulty e
    ++ " | " ++ formatTimeSecs (timeTaken e)
    ++ " | Mistakes: " ++ show (mistakesMade e)
    ++ " | Score: "    ++ show (finalScore e)
    ++ " | "           ++ date e

formatTimeSecs :: Int -> String
formatTimeSecs secs =
  let m = secs `div` 60
      s = secs `mod` 60
  in pad m ++ ":" ++ pad s
  where pad n = (if n < 10 then "0" else "") ++ show n