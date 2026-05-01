module Utils where

import Board
import Difficulty
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath ((</>))
import Control.Exception (catch, SomeException)

isOriginalCell :: Board -> Row -> Col -> Bool
isOriginalCell original row col = original !! row !! col /= 0

isSolved :: Board -> Board -> Bool
isSolved player solution = player == solution

-- Profile + Session persistence
profilesFile :: FilePath
profilesFile = "profiles.txt"

sessionsDir :: FilePath
sessionsDir = "sessions"

data SessionData = SessionData
  { sPuzzle      :: Board
  , sSolution    :: Board
  , sPlayerBoard :: Board
  , sOriginal    :: Board
  , sCurRow      :: Int
  , sCurCol      :: Int
  , sDifficulty  :: Difficulty
  , sElapsed     :: Int
  , sMistakes    :: Int
  , sHintsLeft   :: Int
  } deriving (Show, Read)

loadProfiles :: IO [String]
loadProfiles = do
  contents <- readFile profilesFile `catch` handleMissing
  return (filter (not . null) (lines contents))
  where
    handleMissing :: SomeException -> IO String
    handleMissing _ = return ""

saveProfiles :: [String] -> IO ()
saveProfiles ps = writeFile profilesFile (unlines ps)

addProfile :: String -> IO ()
addProfile name = do
  ps <- loadProfiles
  if name `elem` ps
    then return ()
    else saveProfiles (ps ++ [name])

sessionPath :: String -> FilePath
sessionPath name = sessionsDir </> (sanitize name ++ ".txt")

sanitize :: String -> String
sanitize = map (\c -> if c == ' ' then '_' else c)

saveSession :: String -> SessionData -> IO ()
saveSession name session = do
  createDirectoryIfMissing True sessionsDir
  writeFile (sessionPath name) (show session)

loadSession :: String -> IO (Maybe SessionData)
loadSession name = do
  let path = sessionPath name
  exists <- doesFileExist path
  if not exists
    then return Nothing
    else do
      contents <- readFile path
      return $ case reads contents of
        [(s, "")] -> Just s
        _         -> Nothing

deleteSession :: String -> IO ()
deleteSession name = do
  let path = sessionPath name
  exists <- doesFileExist path
  if exists then removeFile path else return ()