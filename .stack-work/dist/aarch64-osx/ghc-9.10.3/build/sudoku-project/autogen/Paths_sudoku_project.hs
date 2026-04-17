{-# LANGUAGE CPP #-}
{-# LANGUAGE NoRebindableSyntax #-}
#if __GLASGOW_HASKELL__ >= 810
{-# OPTIONS_GHC -Wno-prepositive-qualified-module #-}
#endif
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module Paths_sudoku_project (
    version,
    getBinDir, getLibDir, getDynLibDir, getDataDir, getLibexecDir,
    getDataFileName, getSysconfDir
  ) where


import qualified Control.Exception as Exception
import qualified Data.List as List
import Data.Version (Version(..))
import System.Environment (getEnv)
import Prelude


#if defined(VERSION_base)

#if MIN_VERSION_base(4,0,0)
catchIO :: IO a -> (Exception.IOException -> IO a) -> IO a
#else
catchIO :: IO a -> (Exception.Exception -> IO a) -> IO a
#endif

#else
catchIO :: IO a -> (Exception.IOException -> IO a) -> IO a
#endif
catchIO = Exception.catch

version :: Version
version = Version [0,1,0,0] []

getDataFileName :: FilePath -> IO FilePath
getDataFileName name = do
  dir <- getDataDir
  return (dir `joinFileName` name)

getBinDir, getLibDir, getDynLibDir, getDataDir, getLibexecDir, getSysconfDir :: IO FilePath




bindir, libdir, dynlibdir, datadir, libexecdir, sysconfdir :: FilePath
bindir     = "/Users/adityadev/Desktop/sudoku-project/.stack-work/install/aarch64-osx/3e434b85134686c679e276d6d73bf22495f9362174641c821d3bd4ea0d44cd8f/9.10.3/bin"
libdir     = "/Users/adityadev/Desktop/sudoku-project/.stack-work/install/aarch64-osx/3e434b85134686c679e276d6d73bf22495f9362174641c821d3bd4ea0d44cd8f/9.10.3/lib/aarch64-osx-ghc-9.10.3-fe9c/sudoku-project-0.1.0.0-JWpLQ1lvk1fC3wI4WwUVaz-sudoku-project"
dynlibdir  = "/Users/adityadev/Desktop/sudoku-project/.stack-work/install/aarch64-osx/3e434b85134686c679e276d6d73bf22495f9362174641c821d3bd4ea0d44cd8f/9.10.3/lib/aarch64-osx-ghc-9.10.3-fe9c"
datadir    = "/Users/adityadev/Desktop/sudoku-project/.stack-work/install/aarch64-osx/3e434b85134686c679e276d6d73bf22495f9362174641c821d3bd4ea0d44cd8f/9.10.3/share/aarch64-osx-ghc-9.10.3-fe9c/sudoku-project-0.1.0.0"
libexecdir = "/Users/adityadev/Desktop/sudoku-project/.stack-work/install/aarch64-osx/3e434b85134686c679e276d6d73bf22495f9362174641c821d3bd4ea0d44cd8f/9.10.3/libexec/aarch64-osx-ghc-9.10.3-fe9c/sudoku-project-0.1.0.0"
sysconfdir = "/Users/adityadev/Desktop/sudoku-project/.stack-work/install/aarch64-osx/3e434b85134686c679e276d6d73bf22495f9362174641c821d3bd4ea0d44cd8f/9.10.3/etc"

getBinDir     = catchIO (getEnv "sudoku_project_bindir")     (\_ -> return bindir)
getLibDir     = catchIO (getEnv "sudoku_project_libdir")     (\_ -> return libdir)
getDynLibDir  = catchIO (getEnv "sudoku_project_dynlibdir")  (\_ -> return dynlibdir)
getDataDir    = catchIO (getEnv "sudoku_project_datadir")    (\_ -> return datadir)
getLibexecDir = catchIO (getEnv "sudoku_project_libexecdir") (\_ -> return libexecdir)
getSysconfDir = catchIO (getEnv "sudoku_project_sysconfdir") (\_ -> return sysconfdir)



joinFileName :: String -> String -> FilePath
joinFileName ""  fname = fname
joinFileName "." fname = fname
joinFileName dir ""    = dir
joinFileName dir fname
  | isPathSeparator (List.last dir) = dir ++ fname
  | otherwise                       = dir ++ pathSeparator : fname

pathSeparator :: Char
pathSeparator = '/'

isPathSeparator :: Char -> Bool
isPathSeparator c = c == '/'
