module HelVM.HelPA.Assemblers.Frontend.SblAsm.AsmParser (parseAssemblyText) where

import           HelVM.HelPA.Assemblers.Frontend.SblAsm.Instruction

import           HelVM.HelPA.Assembler.AsmParser.Mega.Parsers
import           HelVM.HelPA.Assembler.Value

import           HelVM.HelIO.Control.Safe

import           Data.Char                                          (isSpace)
import           Text.Megaparsec                                    hiding (Label, many)
import           Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer                         as L

parseAssemblyText :: MonadSafe m => Text -> m InstructionList
parseAssemblyText = liftEitherLegacy . either (Left . show) Right . runParser assemblyParser "SblAsm"

----

assemblyParser :: Parser InstructionList
assemblyParser = catMaybes <$> many (lineParser <* optional eol) <* eof

lineParser :: Parser (Maybe Instruction)
lineParser = notFollowedBy eof *> hspace *> instructionLine <* hspace <* optional (char ';' *> takeWhileP Nothing (/= '\n')) <* lookAhead (void eol <|> eof)

instructionLine :: Parser (Maybe Instruction)
instructionLine = maybeInstruction <$> optional (try (identifierText <* char ':' <* hspace)) <*> optional commandParser

maybeInstruction :: Maybe Text -> Maybe Command -> Maybe Instruction
maybeInstruction Nothing Nothing   = Nothing
maybeInstruction labelName command = Just $ Instruction labelName command

commandParser :: Parser Command
commandParser = directiveParser <|> codeParser

codeParser :: Parser Command
codeParser = Command <$> identifierText <*> many (try (hspace1 *> valueParser))

directiveParser :: Parser Command
directiveParser = Directive . uncurry directive <$> ((,) <$> (char '.' *> identifierText) <*> many (try (hspace1 *> directiveArgParser)))

directive :: Text -> [DirectiveArg] -> Directive
directive "include" [StringArg value] = Include $ toString value
directive "word" (initial : rest) | all isWordArg (initial : rest) = Word $ wordArg initial :| fmap wordArg rest
directive "equ" [IdentifierArg name, IntegerArg value] = Equ (toIdentifier $ toString name) value
directive "ascii" [StringArg value] = Ascii $ toString value
directive "asciiz" [StringArg value] = Asciiz $ toString value
directive "macro" (IdentifierArg name : params) = Macro (toIdentifier $ toString name) [toIdentifier $ toString value | IdentifierArg value <- params]
directive "endm" [] = Endm
directive "ifdef" [IdentifierArg value] = Ifdef $ toIdentifier $ toString value
directive "ifndef" [IdentifierArg value] = Ifndef $ toIdentifier $ toString value
directive "ifeq" [IdentifierArg name, IntegerArg value] = Ifeq (toIdentifier $ toString name) value
directive "ifne" [IdentifierArg name, IntegerArg value] = Ifne (toIdentifier $ toString name) value
directive "else" [] = Else
directive "endif" [] = Endif
directive name args = RawDirective (toIdentifier $ toString name) $ fmap directiveArgText args

isWordArg :: DirectiveArg -> Bool
isWordArg (StringArg _) = False
isWordArg _             = True

wordArg :: DirectiveArg -> IntegerValue
wordArg (IdentifierArg name) = Variable name
wordArg (IntegerArg number)  = Literal number
wordArg (StringArg value)    = Variable value

data DirectiveArg = IdentifierArg Text | IntegerArg Integer | StringArg Text

directiveArgParser :: Parser DirectiveArg
directiveArgParser = (StringArg <$> textParser) <|> (directiveArgument <$> valueParser)

directiveArgument :: IntegerValue -> DirectiveArg
directiveArgument (Literal number) = IntegerArg number
directiveArgument (Variable name)  = IdentifierArg name

directiveArgText :: DirectiveArg -> Text
directiveArgText (IdentifierArg value) = value
directiveArgText (IntegerArg value)    = toText (show value :: String)
directiveArgText (StringArg value)     = value

valueParser :: Parser IntegerValue
valueParser = try literalParser <|> try numberParser <|> (Variable <$> valueTextParser)

literalParser :: Parser IntegerValue
literalParser = Variable . literalSymbol <$> (char '#' *> L.signed pass L.decimal <* notFollowedBy valueContinuation)

numberParser :: Parser IntegerValue
numberParser = Literal <$> (L.signed pass L.decimal <* notFollowedBy valueContinuation)

valueContinuation :: Parser Char
valueContinuation = satisfy (\character -> not (isSpace character) && character /= ';')

valueTextParser :: Parser Text
valueTextParser = toText <$> takeWhile1P (Just "value") (\character -> not (isSpace character) && character /= ';')

identifierText :: Parser Text
identifierText = toText . concat <$> liftA2 (:) (one <$> identifierStart) (many identifierContinuation)

identifierStart :: Parser Char
identifierStart = letterChar <|> oneOf ("_$" :: String)

identifierContinuation :: Parser String
identifierContinuation = (one <$> (alphaNumChar <|> oneOf ("_$" :: String))) <|> ("::" <$ try (string "::"))
