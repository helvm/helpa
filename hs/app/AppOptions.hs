module AppOptions where

import qualified HelVM.HelPA.Assemblers.Backend.ASQ.API.AssemblyOptions as ASQ
import           HelVM.HelPA.Assemblers.Backend.ASQ.API.QuestionMark
import           HelVM.HelPA.Assemblers.Backend.ASQ.API.Version

import           HelVM.HelPA.Assemblers.Backend.WSA.API.TokenType
import qualified HelVM.HelPA.Assemblers.Backend.WSA.AssemblyOptions     as WSA

import           HelVM.HelPA.Assembler.API.Separator

import           Options.Applicative

optionParser :: Parser AppOptions
optionParser = AppOptions
  <$> langCommandParser
  <*> switch (long "print-logs" <> short 'L' <> help "Print logs to stderr")
  <*> argument str (metavar "FILE" <> help "File to assemble")
  <*> argument str (metavar "DIR" <> help "Directory with library" <> value "." <> showDefault)

langCommandParser :: Parser LangCommand
langCommandParser = subparser
  (  command "hapapl" (info (pure HAPAPLCommand <**> helper) (progDesc "HAPAPL assembler"))
  <> command "asq"    (info (asqParser <**> helper) (progDesc "ASQ assembler"))
  <> command "sblasm" (info (sblAsmParser <**> helper) (progDesc "SblAsm assembler"))
  <> command "eas"    (info (pure EASCommand <**> helper) (progDesc "EAS assembler"))
  <> command "wsa"    (info (wsaParser <**> helper) (progDesc "WhiteSpace assembler"))
  <> command "piet"   (info (pietParser <**> helper) (progDesc "Piet assembler"))
  )

asqParser :: Parser LangCommand
asqParser = ASQCommand <$> asqAssemblyOptionsParser

sblAsmParser :: Parser LangCommand
sblAsmParser = SblAsmCommand <$> asqAssemblyOptionsParser <*> flag SblAsmMachineCode SblAsmAsqSource (long "emit-asq" <> help "Emit preprocessed source in ASQ syntax")

asqAssemblyOptionsParser :: Parser ASQ.AssemblyOptions
asqAssemblyOptionsParser = ASQ.AssemblyOptions
  <$> flag Space EOL (long "eolSeparator" <> short 'S' <> help "Use EOL separator")
  <*> flag CurrentAddress NextAddress (long "nextAddressForQuestionMark" <> short 'Q' <> help "Use next address for question mark")
  <*> switch (long "addOutLabel" <> help "Add OUT label")
  <*> option auto (long "version" <> short 'V' <> help "ASQ assembler version" <> value defaultVersion <> showDefault)

wsaParser :: Parser LangCommand
wsaParser = WSACommand <$> (WSA.AssemblyOptions
  <$> option auto (long "tokenType" <> short 'T' <> help "WhiteSpace token type" <> value defaultTokenType <> showDefault)
  <*> switch (long "debug" <> short 'D' <> help "Generate debug instructions")
  <*> switch (long "startOfInstruction" <> short 'S' <> help "Add start of instruction")
  <*> switch (long "endOfLine" <> short 'E' <> help "Add EOL"))

pietParser :: Parser LangCommand
pietParser = PIETCommand <$> option (eitherReader parsePietPpmFormat) (long "ppm-format" <> metavar "p3|p6" <> help "Piet PPM format" <> value P6 <> showDefault)

parsePietPpmFormat :: String -> Either String PietPpmFormat
parsePietPpmFormat "p3" = Right P3
parsePietPpmFormat "P3" = Right P3
parsePietPpmFormat "p6" = Right P6
parsePietPpmFormat "P6" = Right P6
parsePietPpmFormat _    = Left "Expected p3 or p6"

data AppOptions = AppOptions
  { langCommand :: !LangCommand
  , printLogs   :: !Bool
  , file        :: !FilePath
  , dir         :: !FilePath
  }

data LangCommand
  = HAPAPLCommand
  | ASQCommand !ASQ.AssemblyOptions
  | SblAsmCommand !ASQ.AssemblyOptions !SblAsmOutput
  | EASCommand
  | WSACommand !WSA.AssemblyOptions
  | PIETCommand !PietPpmFormat

data SblAsmOutput = SblAsmMachineCode | SblAsmAsqSource

data PietPpmFormat = P3 | P6
  deriving stock (Eq, Show)
