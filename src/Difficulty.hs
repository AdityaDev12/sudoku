module Difficulty where

data Difficulty = VeryEasy | Easy | Medium | Hard
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- Number of cells to REMOVE from a full board (81 cells total)
-- VeryEasy: 50–55 clues → remove 26–31 cells
-- Easy:     36–45 clues → remove 36–45 cells
-- Medium:   27–35 clues → remove 46–54 cells
-- Hard:     17–26 clues → remove 55–64 cells
cellsToRemove :: Difficulty -> (Int, Int)
cellsToRemove VeryEasy = (26, 31)  -- leaves 50–55 clues
cellsToRemove Easy     = (36, 45)  -- leaves 36–45 clues
cellsToRemove Medium   = (46, 54)  -- leaves 27–35 clues
cellsToRemove Hard     = (55, 64)  -- leaves 17–26 clues

-- Score multiplier per difficulty (used in Scores.hs)
difficultyMultiplier :: Difficulty -> Double
difficultyMultiplier VeryEasy = 1.0
difficultyMultiplier Easy     = 1.5
difficultyMultiplier Medium   = 2.0
difficultyMultiplier Hard     = 3.0

-- Display label shown in UI status bar
difficultyLabel :: Difficulty -> String
difficultyLabel VeryEasy = "Very Easy"
difficultyLabel Easy     = "Easy"
difficultyLabel Medium   = "Medium"
difficultyLabel Hard     = "Hard"

-- All difficulties in menu order
allDifficulties :: [Difficulty]
allDifficulties = [VeryEasy, Easy, Medium, Hard]