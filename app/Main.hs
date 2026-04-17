module Main where

import Brick
import Brick.Widgets.Core
import Brick.Widgets.Border
import Brick.Widgets.Border.Style
import Brick.Widgets.Center
import qualified Graphics.Vty as V
import Data.Time.Clock (getCurrentTime, diffUTCTime, UTCTime)
import Control.Monad.IO.Class (liftIO)

import Board
import Solver
import Difficulty
import Scores
import Utils

-- App state
data Screen = MenuScreen | GameScreen | SolvedScreen | LeaderboardScreen

data GameState = GameState
  { screen      :: Screen
  , puzzle      :: Board
  , solution    :: Board
  , playerBoard :: Board
  , original    :: Board
  , curRow      :: Int
  , curCol      :: Int
  , diff        :: Difficulty
  , startTime   :: Maybe UTCTime
  , elapsed     :: Int
  , mistakes    :: Int
  , hintsLeft   :: Int
  , message     :: String
  , scores      :: [ScoreEntry]
  , menuSel     :: Int
  }

data Name = GameBoard deriving (Eq, Ord, Show)

initialState :: GameState
initialState = GameState
  { screen      = MenuScreen
  , puzzle      = emptyBoard
  , solution    = emptyBoard
  , playerBoard = emptyBoard
  , original    = emptyBoard
  , curRow      = 0
  , curCol      = 0
  , diff        = Easy
  , startTime   = Nothing
  , elapsed     = 0
  , mistakes    = 0
  , hintsLeft   = 3
  , message     = ""
  , scores      = []
  , menuSel     = 0
  }

app :: App GameState V.Event Name
app = App
  { appDraw         = drawUI
  , appHandleEvent  = handleEvent
  , appStartEvent   = return ()
  , appAttrMap      = const theAttrMap
  , appChooseCursor = neverShowCursor
  }

-- Attribute map for colors
theAttrMap :: AttrMap
theAttrMap = attrMap V.defAttr
  [ (attrName "selected",  V.black `on` V.cyan)
  , (attrName "original",  fg V.white)
  , (attrName "player",    fg V.green)
  , (attrName "mistake",   fg V.red)
  , (attrName "solved",    fg V.yellow)
  , (attrName "title",     fg V.cyan)
  , (attrName "hint",      fg V.magenta)
  ]

-- DRAWING
drawUI :: GameState -> [Widget Name]
drawUI gs = case screen gs of
  MenuScreen       -> [drawMenu gs]
  GameScreen       -> [drawGame gs]
  SolvedScreen     -> [drawSolved gs]
  LeaderboardScreen -> [drawLeaderboard gs]

drawMenu :: GameState -> Widget Name
drawMenu gs = center $ withBorderStyle unicodeRounded $ border $
  vBox
  [ withAttr (attrName "title") $ hCenter $ str "╔══════════════════╗"
  , withAttr (attrName "title") $ hCenter $ str "║   S U D O K U   ║"
  , withAttr (attrName "title") $ hCenter $ str "╚══════════════════╝"
  , str " "
  , hCenter $ str "Select Difficulty:"
  , str " "
  , drawMenuItem gs 0 "  Easy  "
  , drawMenuItem gs 1 "  Medium"
  , drawMenuItem gs 2 "  Hard  "
  , str " "
  , hCenter $ str "[ L ] Leaderboard"
  , str " "
  , hCenter $ str "↑↓ to select, Enter to start, Q to quit"
  ]

drawMenuItem :: GameState -> Int -> String -> Widget Name
drawMenuItem gs i label =
  hCenter $ if menuSel gs == i
    then withAttr (attrName "selected") $ str $ "▶ " ++ label ++ " ◀"
    else str $ "  " ++ label ++ "  "

drawGame :: GameState -> Widget Name
drawGame gs =
  center $ vBox
  [ withAttr (attrName "title") $ hCenter $ str "═══ SUDOKU ═══"
  , hCenter $ str $ "Difficulty: " ++ show (diff gs) ++
      "   Time: " ++ formatTime (elapsed gs) ++
      "   Hints: " ++ show (hintsLeft gs) ++
      "   Mistakes: " ++ show (mistakes gs)
  , str " "
  , hCenter $ drawBoard gs
  , str " "
  , hCenter $ str $ message gs
  , str " "
  , hCenter $ str "[H]int  [S]olve  [R]eset  [Q]uit"
  , hCenter $ str "Arrow keys to move, 1-9 to fill, 0 to clear"
  ]

drawBoard :: GameState -> Widget Name
drawBoard gs =
  withBorderStyle unicodeRounded $ border $
  vBox [ drawBoardRow gs r | r <- [0..8] ]

drawBoardRow :: GameState -> Row -> Widget Name
drawBoardRow gs r =
  hBox $
  [ if c `elem` [3,6]
      then str "│" <+> drawCell gs r c
      else drawCell gs r c
  | c <- [0..8] ]
  ++
  (if r `elem` [2,5]
    then [str "\n───────┼───────┼───────"]
    else [])

drawCell :: GameState -> Row -> Col -> Widget Name
drawCell gs r c =
  let val      = playerBoard gs !! r !! c
      isOrig   = isOriginalCell (original gs) r c
      isSel    = curRow gs == r && curCol gs == c
      solVal   = solution gs !! r !! c
      isBad    = val /= 0 && val /= solVal
      cellStr  = " " ++ (if val == 0 then "." else show val) ++ " "
      widget   = str cellStr
  in if isSel
       then withAttr (attrName "selected") widget
       else if isBad
         then withAttr (attrName "mistake") widget
         else if isOrig
           then withAttr (attrName "original") widget
           else withAttr (attrName "player") widget

drawSolved :: GameState -> Widget Name
drawSolved gs = center $ withBorderStyle unicodeRounded $ border $
  vBox
  [ withAttr (attrName "solved") $ hCenter $ str "🎉 PUZZLE SOLVED! 🎉"
  , str " "
  , hCenter $ str $ "Time: " ++ formatTime (elapsed gs)
  , hCenter $ str $ "Difficulty: " ++ show (diff gs)
  , hCenter $ str $ "Mistakes: " ++ show (mistakes gs)
  , str " "
  , hCenter $ str "Press Enter to save score"
  , hCenter $ str "Press Q to quit"
  ]

drawLeaderboard :: GameState -> Widget Name
drawLeaderboard gs = center $ withBorderStyle unicodeRounded $ border $
  vBox $
  [ withAttr (attrName "title") $ hCenter $ str "═══ LEADERBOARD ═══"
  , str " "
  ] ++
  (if null (scores gs)
    then [hCenter $ str "No scores yet!"]
    else map drawScore (take 10 (scores gs)))
  ++
  [ str " "
  , hCenter $ str "Press Q to go back"
  ]

drawScore :: ScoreEntry -> Widget Name
drawScore e = hCenter $ str $
  playerName e ++ " | " ++ difficulty e ++ " | " ++ formatTime (timeTaken e)

-- EVENT HANDLING
handleEvent :: BrickEvent Name V.Event -> EventM Name GameState ()
handleEvent (VtyEvent ev) = do
  gs <- get
  case screen gs of
    MenuScreen        -> handleMenu gs ev
    GameScreen        -> handleGame gs ev
    SolvedScreen      -> handleSolved gs ev
    LeaderboardScreen -> handleLeaderboard gs ev
handleEvent _ = return ()

handleMenu :: GameState -> V.Event -> EventM Name GameState ()
handleMenu gs ev = case ev of
  V.EvKey V.KUp []        -> put gs { menuSel = max 0 (menuSel gs - 1) }
  V.EvKey V.KDown []      -> put gs { menuSel = min 2 (menuSel gs + 1) }
  V.EvKey V.KEnter []     -> do
    let d = [Easy, Medium, Hard] !! menuSel gs
    (p, sol) <- liftIO $ generatePuzzle d
    t <- liftIO getCurrentTime
    put gs { screen = GameScreen, puzzle = p, solution = sol
           , playerBoard = p, original = p, diff = d
           , startTime = Just t, elapsed = 0, mistakes = 0
           , hintsLeft = 3, message = "" }
  V.EvKey (V.KChar 'l') [] -> do
    sc <- liftIO loadScores
    put gs { screen = LeaderboardScreen, scores = sc }
  V.EvKey (V.KChar 'q') [] -> halt
  _ -> return ()

handleGame :: GameState -> V.Event -> EventM Name GameState ()
handleGame gs ev = case ev of
  V.EvKey V.KUp []    -> put gs { curRow = max 0 (curRow gs - 1) }
  V.EvKey V.KDown []  -> put gs { curRow = min 8 (curRow gs + 1) }
  V.EvKey V.KLeft []  -> put gs { curCol = max 0 (curCol gs - 1) }
  V.EvKey V.KRight [] -> put gs { curCol = min 8 (curCol gs + 1) }

  V.EvKey (V.KChar c) [] | c `elem` ['1'..'9'] -> do
    let r   = curRow gs
        col = curCol gs
        val = read [c] :: Int
    if isOriginalCell (original gs) r col
      then put gs { message = "Can't change original cells!" }
      else do
        let newBoard = setValue (playerBoard gs) r col val
            correct  = solution gs !! r !! col
            newMistakes = if val /= correct then mistakes gs + 1 else mistakes gs
            msg = if val /= correct then "Wrong number!" else ""
        t <- liftIO getCurrentTime
        let newElapsed = case startTime gs of
              Nothing -> elapsed gs
              Just st -> round (diffUTCTime t st) + elapsed gs
        if isComplete newBoard && isBoardValid newBoard
          then put gs { playerBoard = newBoard, elapsed = newElapsed
                      , screen = SolvedScreen, message = "" }
          else put gs { playerBoard = newBoard, mistakes = newMistakes
                      , elapsed = newElapsed, message = msg }

  V.EvKey (V.KChar '0') [] -> do
    let r = curRow gs; c = curCol gs
    if isOriginalCell (original gs) r c
      then put gs { message = "Can't change original cells!" }
      else put gs { playerBoard = setValue (playerBoard gs) r c 0, message = "" }

  V.EvKey (V.KChar 'h') [] ->
    if hintsLeft gs <= 0
      then put gs { message = "No hints left!" }
      else case getHint (playerBoard gs) (solution gs) of
        Nothing     -> put gs { message = "Board is complete!" }
        Just (r,c,v) -> put gs
          { playerBoard = setValue (playerBoard gs) r c v
          , hintsLeft = hintsLeft gs - 1
          , message = "Hint used!" }

  V.EvKey (V.KChar 's') [] -> do
    put gs { playerBoard = solution gs, message = "Board solved!", screen = SolvedScreen }

  V.EvKey (V.KChar 'r') [] -> do
    put gs { playerBoard = puzzle gs, message = "Board reset!", mistakes = 0 }

  V.EvKey (V.KChar 'q') [] -> put gs { screen = MenuScreen }
  _ -> return ()

handleSolved :: GameState -> V.Event -> EventM Name GameState ()
handleSolved gs ev = case ev of
  V.EvKey V.KEnter [] -> do
    liftIO $ saveScore "Player" (diff gs) (elapsed gs)
    put gs { screen = MenuScreen }
  V.EvKey (V.KChar 'q') [] -> halt
  _ -> return ()

handleLeaderboard :: GameState -> V.Event -> EventM Name GameState ()
handleLeaderboard gs ev = case ev of
  V.EvKey (V.KChar 'q') [] -> put gs { screen = MenuScreen }
  _ -> return ()

main :: IO ()
main = do
  finalState <- defaultMain app initialState
  return ()