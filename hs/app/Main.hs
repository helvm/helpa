module Main where

import           AppOptions
import qualified HelVM.HelPA.Assemblers.Backend.ASQ.Assembler     as ASQ

import qualified HelVM.HelPA.Assemblers.Backend.EAS.Assembler     as EAS

import qualified HelVM.HelPA.Assemblers.Frontend.Piet.Assembler   as Piet
import qualified HelVM.HelPA.Assemblers.Frontend.SblAsm.Assembler as SblAsm
import qualified HelVM.HelPA.Assemblers.Frontend.WSA.Assembler    as WSA

import           HelVM.HelPA.Assembler.API.SourcePath

import           HelVM.HelPA.Assembler.IO.BusinessIO

import qualified Data.ByteString                                  as ByteString
import           System.FilePath.Posix                            (replaceExtension)


import           HelVM.HelIO.Control.Control
import           HelVM.HelIO.Control.Safe

import           Options.Applicative

main :: IO ()
main = run =<< execParser opts where
  opts = info (optionParser <**> helper)
      ( fullDesc
     <> header "HelPA: Heavenly Esoteric Little Portable Assembler to Esoteric Languages implemented in Haskell"
     <> progDesc "Assemble source files using a language subcommand." )

run :: AppOptions -> IO ()
run options@AppOptions {langCommand = PIETCommand format} = writeFileBS (replaceExtension (file options) "ppm") =<< controlTToIO (printLogs options) (assemblePiet format (sourcePath options))
run options = putTextLn =<< controlTToIO (printLogs options) (eval (langCommand options) (sourcePath options))

assemblePiet :: BIO m => PietPpmFormat -> SourcePath -> m ByteString.ByteString
assemblePiet P3 = Piet.assembleFileP3
assemblePiet P6 = Piet.assembleFile

sourcePath :: AppOptions -> SourcePath
sourcePath options = SourcePath {dirPath = dir options, filePath = file options}

eval :: BIO m => LangCommand -> SourcePath -> m Text
eval HAPAPLCommand                             = hapapl
eval (ASQCommand options)                      = ASQ.assembleFile options
eval (SblAsmCommand options SblAsmMachineCode) = SblAsm.assembleFileWithOptions options
eval (SblAsmCommand _ SblAsmAsqSource)         = SblAsm.assembleAsqFile
eval EASCommand                                = EAS.assembleFile
eval (WSACommand options)                      = WSA.assembleFile options
eval (PIETCommand _)                           = const (liftError "Piet assembler writes a PPM file")

hapapl :: BIO m => SourcePath -> m Text
hapapl _ = liftError "HAPAPL is not supported now"
