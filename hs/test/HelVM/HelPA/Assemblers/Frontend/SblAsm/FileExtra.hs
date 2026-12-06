module HelVM.HelPA.Assemblers.Frontend.SblAsm.FileExtra (
  buildAbsolutePathToSqFile,
  buildAbsolutePathToIlFile,
  buildAbsolutePathToAsqFile,
  buildAbsolutePathToAsqSourceFile,
  buildAsqFileName,
  asqDir,
  lang,
) where

import           System.FilePath.Posix

buildAbsolutePathToSqFile :: FilePath -> FilePath
buildAbsolutePathToSqFile fileName = "sblasm" </> "sq" </> fileName <.> "sq"

buildAbsolutePathToIlFile :: FilePath -> FilePath
buildAbsolutePathToIlFile fileName = "sblasm" </> "il" </> fileName <.> "il"

buildAbsolutePathToAsqFile :: FilePath -> FilePath
buildAbsolutePathToAsqFile fileName = asqDir </> buildAsqFileName fileName

buildAbsolutePathToAsqSourceFile :: FilePath -> FilePath
buildAbsolutePathToAsqSourceFile fileName = "sblasm" </> "asq" </> fileName <.> "asq"

buildAsqFileName :: FilePath -> FilePath
buildAsqFileName fileName = fileName <.> lang

asqDir :: FilePath
asqDir = dir </> "asq" </> "sblasm"

dir :: FilePath
dir = "examples"

lang :: FilePath
lang = "asq"
