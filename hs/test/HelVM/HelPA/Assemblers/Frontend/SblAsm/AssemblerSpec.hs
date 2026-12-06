module HelVM.HelPA.Assemblers.Frontend.SblAsm.AssemblerSpec (spec) where

import           HelVM.HelPA.Assemblers.Backend.ASQ.AssemblyOptionsExtra
import qualified HelVM.HelPA.Assemblers.Backend.ASQ.EsoLangs.Assembler   as ASQ
import           HelVM.HelPA.Assemblers.Frontend.SblAsm.Assembler
import           HelVM.HelPA.Assemblers.Frontend.SblAsm.FileExtra

import           HelVM.HelPA.Assembler.API.SourcePath

import           HelVM.Expectations
import           HelVM.GoldenExpectations
import           HelVM.HelIO.Control.Control

import           System.FilePath.Posix

import           Test.Hspec                                              (Spec, SpecWith, describe, it)

spec :: Spec
spec = describe "SblAsm" $ sequence_
  [ describe "assembleFile" $ forM_ sblAsmFixtures assembleFixture
  , describe "assembleAsqFile" $ forM_ sblAsmFixtures assembleAsqFixture
  , it "generated ASQ source reassembles identically" $ ((==) <$> assembleFileWithOptions defaultAssemblyOptionsForTest (fixturePath "fixtures" "helloworld") <*> assembleThroughAsq (fixturePath "fixtures" "helloworld")) `shouldControlT` True
  ]

sblAsmFixtures :: [(FilePath, FilePath)]
sblAsmFixtures = [ ("fixtures", "add_sub_literals")
                 , ("fixtures", "ascii_asciiz")
                 , ("fixtures", "helloworld")
                 , ("fixtures", "include")
                 , ("examples", "msg_macros")
                 ]

assembleFixture :: (FilePath, FilePath) -> SpecWith ()
assembleFixture (sourceDir, fileBase) = it fileBase $ assembleFileWithOptions defaultAssemblyOptionsForTest (fixturePath sourceDir fileBase) `goldenShouldControlT` buildAbsolutePathToSqFile ("assembleFile" </> sourceDir </> fileBase)

fixturePath :: FilePath -> FilePath -> SourcePath
fixturePath sourceDir fileBase = SourcePath {dirPath = asqDir, filePath = asqDir </> sourceDir </> fileBase <.> "asq"}

assembleAsqFixture :: (FilePath, FilePath) -> SpecWith ()
assembleAsqFixture (sourceDir, fileBase) = it fileBase $ assembleAsqFile (fixturePath sourceDir fileBase) `goldenShouldControlT` buildAbsolutePathToAsqSourceFile ("assembleAsqFile" </> sourceDir </> fileBase)

assembleThroughAsq :: SourcePath -> ControlT IO Text
assembleThroughAsq = ASQ.assembleText defaultAssemblyOptionsForTest <=< assembleAsqFile
