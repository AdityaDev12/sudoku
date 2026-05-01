module Main where

import Brick
import Brick.Main (customMainWithDefaultVty)
import Brick.Widgets.Core
import Brick.Widgets.Border
import Brick.Widgets.Border.Style
import Brick.Widgets.Center
import Brick.BChan (newBChan, writeBChan)
import qualified Graphics.Vty as V
import Data.Time.Clock (getCurrentTime, UTCTime)
import Control.Monad.IO.Class (liftIO)
import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forever, when)
import Data.List (sortBy, groupBy)

import Board
import Generator
import Solver
import Difficulty
import Scores
import Utils

data AppEvent = Tick

-- ─────────────────────────────────────────────────────────────────────────────
-- State
-- ─────────────────────────────────────────────────────────────────────────────

data Screen
  = ProfileSelectScreen
  | NameInputScreen
  | MenuScreen
  | GameScreen
  | LeaderboardScreen

data GameState = GameState
  { screen        :: Screen
  , puzzle        :: Board
  , solution      :: Board
  , playerBoard   :: Board
  , original      :: Board
  , curRow        :: Int
  , curCol        :: Int
  , diff          :: Difficulty
  , startTime     :: Maybe UTCTime  -- Nothing = timer hasn't started yet
  , timerRunning  :: Bool           -- True only after first keypress in game
  , elapsed       :: Int
  , mistakes      :: Int
  , hintsLeft     :: Int
  , message       :: String
  , scores        :: [ScoreEntry]
  , menuSel       :: Int
  , currentPlayer :: String
  , profiles      :: [String]
  , profileSel    :: Int
  , nameInput     :: String
  , showSolution  :: Bool
  , scoreSaved    :: Bool
  , paused        :: Bool
  , gameWon       :: Bool
  }

data Name = GameBoard deriving (Eq, Ord, Show)

initialState :: GameState
initialState = GameState
  { screen        = ProfileSelectScreen
  , puzzle        = emptyBoard
  , solution      = emptyBoard
  , playerBoard   = emptyBoard
  , original      = emptyBoard
  , curRow        = 0
  , curCol        = 0
  , diff          = Easy
  , startTime     = Nothing
  , timerRunning  = False
  , elapsed       = 0
  , mistakes      = 0
  , hintsLeft     = 3
  , message       = ""
  , scores        = []
  , menuSel       = 0
  , currentPlayer = ""
  , profiles      = []
  , profileSel    = 0
  , nameInput     = ""
  , showSolution  = False
  , scoreSaved    = False
  , paused        = False
  , gameWon       = False
  }

-- ─────────────────────────────────────────────────────────────────────────────
-- App
-- ─────────────────────────────────────────────────────────────────────────────

app :: App GameState AppEvent Name
app = App
  { appDraw         = drawUI
  , appHandleEvent  = handleEvent
  , appStartEvent   = do
      gs <- get
      ps <- liftIO loadProfiles
      if null ps
        then put gs { screen = NameInputScreen, profiles = [] }
        else put gs { screen = ProfileSelectScreen, profiles = ps, profileSel = 0 }
  , appAttrMap      = const theAttrMap
  , appChooseCursor = neverShowCursor
  }

theAttrMap :: AttrMap
theAttrMap = attrMap V.defAttr
  [ (attrName "selected",  V.black `on` V.cyan)
  , (attrName "original",  fg V.white)
  , (attrName "player",    fg V.green)
  , (attrName "mistake",   fg V.red)
  , (attrName "solved",    fg V.yellow)
  , (attrName "title",     fg V.cyan)
  , (attrName "hint",      fg V.magenta)
  , (attrName "solution",  fg V.white)
  , (attrName "diffcell",  fg V.magenta)
  ]

-- ─────────────────────────────────────────────────────────────────────────────
-- Drawing
-- ─────────────────────────────────────────────────────────────────────────────

drawUI :: GameState -> [Widget Name]
drawUI gs = case screen gs of
  ProfileSelectScreen -> [drawProfileSelect gs]
  NameInputScreen     -> [drawNameInput gs]
  MenuScreen          -> [drawMenu gs]
  GameScreen          -> [drawGame gs]
  LeaderboardScreen   -> [drawLeaderboard gs]

drawProfileSelect :: GameState -> Widget Name
drawProfileSelect gs = center $ withBorderStyle unicodeRounded $ border $
  vBox $
  [ withAttr (attrName "title") $ hCenter $ str "═══ SELECT PROFILE ═══"
  , str " "
  ] ++
  ( if null (profiles gs)
      then [hCenter $ str "No profiles yet! Press N to create one."]
      else map (drawProfileItem gs) (zip [0..] (profiles gs))
  ) ++
  [ str " "
  , hCenter $ str "[N] New Profile   [Q] Quit"
  ]

drawProfileItem :: GameState -> (Int, String) -> Widget Name
drawProfileItem gs (i, name) =
  hCenter $ if profileSel gs == i
    then withAttr (attrName "selected") $ str $ "▶ " ++ name ++ " ◀"
    else str $ "  " ++ name ++ "  "

drawNameInput :: GameState -> Widget Name
drawNameInput gs = center $ withBorderStyle unicodeRounded $ border $
  vBox
  [ withAttr (attrName "title") $ hCenter $ str "═══ CREATE PROFILE ═══"
  , str " "
  , hCenter $ str "Enter your name:"
  , str " "
  , hCenter $ withAttr (attrName "selected") $ str (nameInput gs ++ "_")
  , str " "
  , hCenter $ str "Press Enter to save, Esc to cancel"
  ]

-- Menu lists all 4 difficulties
drawMenu :: GameState -> Widget Name
drawMenu gs = center $ withBorderStyle unicodeRounded $ border $
  vBox
  [ withAttr (attrName "title") $ hCenter $ str "╔══════════════════╗"
  , withAttr (attrName "title") $ hCenter $ str "║   S U D O K U   ║"
  , withAttr (attrName "title") $ hCenter $ str "╚══════════════════╝"
  , str " "
  , hCenter $ str $ "Player: " ++ currentPlayer gs
  , str " "
  , hCenter $ str "Select Difficulty:"
  , str " "
  , drawMenuItem gs 0 "  Very Easy  "
  , drawMenuItem gs 1 "  Easy       "
  , drawMenuItem gs 2 "  Medium     "
  , drawMenuItem gs 3 "  Hard       "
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
  let statusBar =
        hCenter $ str $
          "Player: " ++ currentPlayer gs ++
          "   Difficulty: " ++ difficultyLabel (diff gs) ++
          "   Time: " ++ formatTimeSecs (elapsed gs) ++
          "   Hints: " ++ show (hintsLeft gs) ++
          "   Mistakes: " ++ show (mistakes gs)

      boardArea =
        if showSolution gs
          then hBox
               [ vBox [ hCenter $ withAttr (attrName "title") $ str "Your board"
                      , hCenter $ drawBoardGrid (drawPlayerCell gs)
                      ]
               , padLeft (Pad 6) $
                   vBox [ hCenter $ withAttr (attrName "title") $ str "Solution"
                        , hCenter $ drawBoardGrid (drawSolutionCell gs)
                        ]
               ]
          else hCenter $ drawBoardGrid (drawPlayerCell gs)

      base =
        center $ vBox
        [ withAttr (attrName "title") $ hCenter $ str "═══ SUDOKU ═══"
        , statusBar
        , str " "
        , boardArea
        , str " "
        , hCenter $ str $ message gs
        , str " "
        , hCenter $ str "[H]int  [S]olve  [R]eset  [B]ack  [P]ause  [Q]uit"
        , hCenter $ str "Arrow keys to move, 1-9 to fill, 0 to clear"
        ]

      pausedOverlay =
        centerLayer $ withBorderStyle unicodeRounded $ border $
          vBox [ hCenter $ withAttr (attrName "title") $ str "Paused"
               , str " "
               , hCenter $ str "Press P to resume"
               ]

      winOverlay =
        centerLayer $ withBorderStyle unicodeRounded $ border $
          vBox
          [ hCenter $ withAttr (attrName "title") $ str "Congratulations!"
          , str " "
          , hCenter $ str $
              currentPlayer gs ++ " solved " ++ difficultyLabel (diff gs) ++
              " in " ++ formatTimeSecs (elapsed gs) ++
              " with " ++ show (mistakes gs) ++ " mistake(s)."
          , hCenter $ str $
              "Score: " ++ show (computeScore (diff gs) (elapsed gs) (mistakes gs))
          , str " "
          , hCenter $ str "Enter: Save & go to leaderboard"
          , hCenter $ str "R: Play again"
          ]

  in if gameWon gs
       then base <=> centerLayer winOverlay
       else if paused gs
         then base <=> centerLayer pausedOverlay
         else base

drawPlayerCell :: GameState -> Row -> Col -> Widget Name
drawPlayerCell gs r c =
  let val     = playerBoard gs !! r !! c
      isOrig  = isOriginalCell (original gs) r c
      isSel   = curRow gs == r && curCol gs == c
      solVal  = solution gs !! r !! c
      isBad   = val /= 0 && val /= solVal
      cellStr = " " ++ (if val == 0 then "." else show val) ++ " "
      w       = str cellStr
  in if isSel
       then withAttr (attrName "selected") w
       else if isBad
         then withAttr (attrName "mistake") w
         else if isOrig
           then withAttr (attrName "original") w
           else withAttr (attrName "player") w

drawSolutionCell :: GameState -> Row -> Col -> Widget Name
drawSolutionCell gs r c =
  let solVal  = solution gs !! r !! c
      plyVal  = playerBoard gs !! r !! c
      isDiff  = plyVal /= solVal
      cellStr = " " ++ show solVal ++ " "
      w       = str cellStr
  in if isDiff
       then withAttr (attrName "diffcell") w
       else withAttr (attrName "solution") w

-- Leaderboard: group by difficulty, sort each group by finalScore desc
drawLeaderboard :: GameState -> Widget Name
drawLeaderboard gs = center $ withBorderStyle unicodeRounded $ border $
  vBox $
  [ withAttr (attrName "title") $ hCenter $ str "═══ LEADERBOARD ═══"
  , str " "
  ] ++
  ( if null (scores gs)
      then [hCenter $ str "No scores yet!"]
      else concatMap drawDiffGroup groupedByDiff
  ) ++
  [ str " "
  , hCenter $ str "Press Q to go back"
  ]
  where
    -- Sort all scores by difficulty label then by finalScore descending
    sorted = sortBy (\a b -> compare (difficulty a) (difficulty b)
                          <> compare (finalScore b) (finalScore a))
                    (scores gs)
    groupedByDiff = groupBy (\a b -> difficulty a == difficulty b) sorted

    drawDiffGroup [] = []
    drawDiffGroup grp@(h:_) =
      [ withAttr (attrName "title") $ hCenter $ str $ "── " ++ difficulty h ++ " ──"
      ] ++
      map (hCenter . str . formatScore) (take 5 grp) ++
      [ str " " ]

-- ─────────────────────────────────────────────────────────────────────────────
-- Event handling
-- ─────────────────────────────────────────────────────────────────────────────

handleEvent :: BrickEvent Name AppEvent -> EventM Name GameState ()
handleEvent (AppEvent Tick) = do
  gs <- get
  case screen gs of
    GameScreen ->
      -- Only tick when the timer has been started by the first keypress
      when (timerRunning gs && not (paused gs) && not (gameWon gs)) $
        put gs { elapsed = elapsed gs + 1 }
    _ -> return ()
handleEvent (VtyEvent ev) = do
  gs <- get
  case screen gs of
    ProfileSelectScreen -> handleProfileSelect gs ev
    NameInputScreen     -> handleNameInput gs ev
    MenuScreen          -> handleMenu gs ev
    GameScreen          -> handleGame gs ev
    LeaderboardScreen   -> handleLeaderboard gs ev
handleEvent _ = return ()

handleProfileSelect :: GameState -> V.Event -> EventM Name GameState ()
handleProfileSelect gs ev = case ev of
  V.EvKey V.KUp []          -> put gs { profileSel = max 0 (profileSel gs - 1) }
  V.EvKey V.KDown []        -> put gs { profileSel = min (length (profiles gs) - 1) (profileSel gs + 1) }
  V.EvKey (V.KChar 'n') []  -> put gs { screen = NameInputScreen, nameInput = "" }
  V.EvKey V.KEnter []       -> do
    let name = profiles gs !! profileSel gs
    mSession <- liftIO $ loadSession name
    now <- liftIO getCurrentTime
    case mSession of
      Just s  -> put (applySession gs name s now)
      Nothing -> put gs { currentPlayer = name, screen = MenuScreen }
  V.EvKey (V.KChar 'q') []  -> halt
  _ -> return ()

handleNameInput :: GameState -> V.Event -> EventM Name GameState ()
handleNameInput gs ev = case ev of
  V.EvKey V.KEsc []      -> put gs { screen = ProfileSelectScreen }
  V.EvKey V.KBS []       -> put gs { nameInput = dropLast (nameInput gs) }
  V.EvKey V.KEnter []    -> do
    let name = nameInput gs
    if null name
      then return ()
      else do
        liftIO $ addProfile name
        ps <- liftIO loadProfiles
        put gs { currentPlayer = name, profiles = ps, screen = MenuScreen, nameInput = "" }
  V.EvKey (V.KChar c) [] -> put gs { nameInput = nameInput gs ++ [c] }
  _ -> return ()

dropLast :: [a] -> [a]
dropLast [] = []
dropLast xs = init xs

handleMenu :: GameState -> V.Event -> EventM Name GameState ()
handleMenu gs ev = case ev of
  V.EvKey V.KUp []        -> put gs { menuSel = max 0 (menuSel gs - 1) }
  V.EvKey V.KDown []      -> put gs { menuSel = min (length allDifficulties - 1) (menuSel gs + 1) }
  V.EvKey V.KEnter []     -> do
    let d = allDifficulties !! menuSel gs
    (p, sol) <- liftIO $ generatePuzzle d
    -- timerRunning = False: timer starts only on first game keypress
    let gs' = gs { screen       = GameScreen
                 , puzzle       = p
                 , solution     = sol
                 , playerBoard  = p
                 , original     = p
                 , diff         = d
                 , startTime    = Nothing
                 , timerRunning = False
                 , elapsed      = 0
                 , mistakes     = 0
                 , hintsLeft    = 3
                 , message      = "Make your first move to start the timer!"
                 , showSolution = False
                 , scoreSaved   = False
                 , paused       = False
                 , gameWon      = False
                 }
    liftIO $ saveSession (currentPlayer gs') (toSession gs')
    put gs'
  V.EvKey (V.KChar 'l') [] -> do
    sc <- liftIO loadScores
    put gs { screen = LeaderboardScreen, scores = sc }
  V.EvKey (V.KChar 'q') [] -> halt
  _ -> return ()

handleGame :: GameState -> V.Event -> EventM Name GameState ()
handleGame gs ev
  | gameWon gs = handleWin gs ev
  | paused gs  = handlePaused gs ev
  | otherwise  = handleActiveGame gs ev

handlePaused :: GameState -> V.Event -> EventM Name GameState ()
handlePaused gs ev = case ev of
  V.EvKey (V.KChar 'p') [] -> put gs { paused = False, message = "" }
  V.EvKey (V.KChar 'q') [] -> do
    liftIO $ saveSession (currentPlayer gs) (toSession gs)
    put gs { screen = MenuScreen }
  _ -> return ()

handleWin :: GameState -> V.Event -> EventM Name GameState ()
handleWin gs ev = case ev of
  V.EvKey V.KEnter [] -> do
    liftIO $ saveScore (currentPlayer gs) (diff gs) (elapsed gs) (mistakes gs)
    sc <- liftIO loadScores
    put gs { screen = LeaderboardScreen, scores = sc, gameWon = False }
  V.EvKey (V.KChar 'r') [] -> do
    (p, sol) <- liftIO $ generatePuzzle (diff gs)
    let gs' = gs { screen       = GameScreen
                 , puzzle       = p
                 , solution     = sol
                 , playerBoard  = p
                 , original     = p
                 , startTime    = Nothing
                 , timerRunning = False
                 , elapsed      = 0
                 , mistakes     = 0
                 , hintsLeft    = 3
                 , message      = "Make your first move to start the timer!"
                 , showSolution = False
                 , scoreSaved   = False
                 , paused       = False
                 , gameWon      = False
                 }
    liftIO $ saveSession (currentPlayer gs') (toSession gs')
    put gs'
  _ -> return ()

-- Start the timer on the very first game interaction
ensureTimerStarted :: GameState -> IO GameState
ensureTimerStarted gs
  | timerRunning gs = return gs
  | otherwise       = do
      now <- getCurrentTime
      return gs { startTime = Just now, timerRunning = True, message = "" }

handleActiveGame :: GameState -> V.Event -> EventM Name GameState ()
handleActiveGame gs ev = case ev of
  -- Navigation: start timer on first move
  V.EvKey V.KUp []    -> do
    gs' <- liftIO $ ensureTimerStarted gs
    put gs' { curRow = max 0 (curRow gs' - 1) }
  V.EvKey V.KDown []  -> do
    gs' <- liftIO $ ensureTimerStarted gs
    put gs' { curRow = min 8 (curRow gs' + 1) }
  V.EvKey V.KLeft []  -> do
    gs' <- liftIO $ ensureTimerStarted gs
    put gs' { curCol = max 0 (curCol gs' - 1) }
  V.EvKey V.KRight [] -> do
    gs' <- liftIO $ ensureTimerStarted gs
    put gs' { curCol = min 8 (curCol gs' + 1) }

  V.EvKey (V.KChar 'p') [] ->
    put gs { paused = True, message = "" }

  -- Number entry: start timer on first entry
  V.EvKey (V.KChar c) [] | c `elem` ['1'..'9'] -> do
    gs0 <- liftIO $ ensureTimerStarted gs
    let r   = curRow gs0
        col = curCol gs0
        val = read [c] :: Int
    if isOriginalCell (original gs0) r col
      then put gs0 { message = "Can't change original cells!" }
      else do
        let newBoard    = setValue (playerBoard gs0) r col val
            correct     = solution gs0 !! r !! col
            newMistakes = if val /= correct then mistakes gs0 + 1 else mistakes gs0
            msg         = if val /= correct then "Wrong number!" else ""
            gs'         = gs0 { playerBoard = newBoard, mistakes = newMistakes, message = msg }
        finalizeMove gs'

  V.EvKey (V.KChar '0') [] -> do
    gs0 <- liftIO $ ensureTimerStarted gs
    let r = curRow gs0; c = curCol gs0
    if isOriginalCell (original gs0) r c
      then put gs0 { message = "Can't change original cells!" }
      else do
        let gs' = gs0 { playerBoard = setValue (playerBoard gs0) r c 0, message = "" }
        liftIO $ saveSession (currentPlayer gs') (toSession gs')
        put gs'

  V.EvKey (V.KChar 'h') [] ->
    if hintsLeft gs <= 0
      then put gs { message = "No hints left!" }
      else case getHint (playerBoard gs) (solution gs) of
        Nothing       -> put gs { message = "Board is complete!" }
        Just (r,c,v)  -> do
          gs0 <- liftIO $ ensureTimerStarted gs
          let gs' = gs0 { playerBoard = setValue (playerBoard gs0) r c v
                        , hintsLeft   = hintsLeft gs0 - 1
                        , message     = "Hint used!"
                        }
          finalizeMove gs'

  V.EvKey (V.KChar 's') [] ->
    put gs { showSolution = True, message = "Reviewing solution. Press B to go back." }

  V.EvKey (V.KChar 'b') [] ->
    put gs { showSolution = False, message = "" }

  V.EvKey (V.KChar 'r') [] -> do
    let gs' = gs { playerBoard  = puzzle gs
                 , message      = "Board reset!"
                 , mistakes     = 0
                 , scoreSaved   = False
                 , timerRunning = False
                 , startTime    = Nothing
                 , elapsed      = 0
                 }
    liftIO $ saveSession (currentPlayer gs') (toSession gs')
    put gs'

  V.EvKey (V.KChar 'q') [] -> do
    liftIO $ saveSession (currentPlayer gs) (toSession gs)
    put gs { screen = MenuScreen }

  _ -> return ()

finalizeMove :: GameState -> EventM Name GameState ()
finalizeMove gs =
  if isSolved (playerBoard gs) (solution gs)
    then do
      liftIO $ deleteSession (currentPlayer gs)
      put gs { gameWon = True, paused = False, showSolution = False, message = "" }
    else do
      liftIO $ saveSession (currentPlayer gs) (toSession gs)
      put gs

handleLeaderboard :: GameState -> V.Event -> EventM Name GameState ()
handleLeaderboard gs ev = case ev of
  V.EvKey (V.KChar 'q') [] -> put gs { screen = MenuScreen }
  _ -> return ()

-- ─────────────────────────────────────────────────────────────────────────────
-- Session persistence helpers
-- ─────────────────────────────────────────────────────────────────────────────

toSession :: GameState -> SessionData
toSession gs = SessionData
  { sPuzzle      = puzzle gs
  , sSolution    = solution gs
  , sPlayerBoard = playerBoard gs
  , sOriginal    = original gs
  , sCurRow      = curRow gs
  , sCurCol      = curCol gs
  , sDifficulty  = diff gs
  , sElapsed     = elapsed gs
  , sMistakes    = mistakes gs
  , sHintsLeft   = hintsLeft gs
  }

applySession :: GameState -> String -> SessionData -> UTCTime -> GameState
applySession gs name s now = gs
  { screen        = GameScreen
  , currentPlayer = name
  , puzzle        = sPuzzle s
  , solution      = sSolution s
  , playerBoard   = sPlayerBoard s
  , original      = sOriginal s
  , curRow        = sCurRow s
  , curCol        = sCurCol s
  , diff          = sDifficulty s
  , startTime     = Just now
  , timerRunning  = True     -- restored session resumes timer immediately
  , elapsed       = sElapsed s
  , mistakes      = sMistakes s
  , hintsLeft     = sHintsLeft s
  , message       = "Session loaded!"
  , showSolution  = False
  , scoreSaved    = False
  , paused        = False
  , gameWon       = False
  }

-- ─────────────────────────────────────────────────────────────────────────────
-- Entry point
-- ─────────────────────────────────────────────────────────────────────────────

main :: IO ()
main = do
  chan <- newBChan 10
  _ <- forkIO $ forever $ do
    writeBChan chan Tick
    threadDelay 1000000
  _ <- customMainWithDefaultVty (Just chan) app initialState
  return ()