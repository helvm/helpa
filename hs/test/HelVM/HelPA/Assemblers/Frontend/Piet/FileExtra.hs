module HelVM.HelPA.Assemblers.Frontend.Piet.FileExtra (
  buildAbsolutePathToPnmFile,
  buildAbsolutePathToPpmFile,
  buildAbsolutePathToIlFile,
  libDir,
  appDir,
  langDir,
  dir,
  lang,
) where

import           System.FilePath.Posix

buildAbsolutePathToPnmFile :: FilePath -> FilePath
buildAbsolutePathToPnmFile fileName = lang </> "pnm" </> fileName <.> "pnm"

buildAbsolutePathToPpmFile :: FilePath -> FilePath -> FilePath
buildAbsolutePathToPpmFile format fileName = lang </> "ppm" </> format </> fileName <.> "ppm"

buildAbsolutePathToIlFile :: FilePath -> FilePath
buildAbsolutePathToIlFile fileName = lang </> "il" </> fileName <.> "il"

libDir :: FilePath
libDir = langDir </> "libs"

appDir :: FilePath
appDir = langDir </> "apps"

langDir :: FilePath
langDir = dir </> lang

dir :: FilePath
dir = "examples"

lang :: FilePath
lang = "piet"
