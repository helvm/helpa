module HelVM.HelPA.Assemblers.Frontend.SblAsm.Instruction where

import           HelVM.HelPA.Assembler.Value

import qualified Data.Text                   as T

-- Current grammar
--program	      := {instruction}
--instruction   := [id ':' ] [command]
--command       := data | code
--data          := 'data' value
--code          := 'subleq' value value [value]
--value	        := number | id


-- Types
type InstructionList = [Instruction]

data Instruction = Instruction (Maybe Label) (Maybe Command)
  deriving stock (Eq , Read , Show)

data Command =
    Directive Directive
  | Command Identifier [IntegerValue]
  | Code Identifier [IntegerValue]
  deriving stock (Eq , Read , Show)

data Directive =
    Include String
  | Word (NonEmpty IntegerValue)
  | Equ Identifier Integer
  | Ascii String
  | Asciiz String
  | Macro Identifier [Identifier]
  | Endm
  | Ifdef Identifier
  | Ifndef Identifier
  | Ifeq Identifier Integer
  | Ifne Identifier Integer
  | Else
  | Endif
  | RawDirective Identifier [Text]
  deriving stock (Eq , Read , Show)

type Label = Identifier

literalSymbol :: Integer -> Identifier
literalSymbol value
  | value < 0 = literalPrefix <> "n" <> toText (show (negate value) :: String)
  | otherwise = literalPrefix <> toText (show value :: String)

literalValue :: Identifier -> Maybe Integer
literalValue name = parseLiteralSuffix =<< T.stripPrefix literalPrefix name

literalPrefix :: Text
literalPrefix = "__sblasm_literal_"

parseLiteralSuffix :: Text -> Maybe Integer
parseLiteralSuffix value = maybe (readInteger value) (fmap negate . readInteger) $ T.stripPrefix "n" value

readInteger :: Text -> Maybe Integer
readInteger = readMaybe . toString
