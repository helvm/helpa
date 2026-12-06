module HelVM.HelPA.Assemblers.Frontend.SblAsm.Assembler (
  assembleFile,
  assembleFileWithOptions,
  assembleText,
  assembleTextWithOptions,
  assembleAsqFile,
  assembleAsqText,
  assembleInstructions,
  preprocessFile,
  preprocessText,
) where

import           HelVM.HelPA.Assemblers.Backend.ASQ.API.AssemblyOptions
import           HelVM.HelPA.Assemblers.Backend.ASQ.API.QuestionMark
import           HelVM.HelPA.Assemblers.Backend.ASQ.API.Version
import           HelVM.HelPA.Assemblers.Backend.ASQ.EsoLangs.AsmParser   (parseExpressionText)
import qualified HelVM.HelPA.Assemblers.Backend.ASQ.EsoLangs.Assembler   as ASQ
import qualified HelVM.HelPA.Assemblers.Backend.ASQ.EsoLangs.Instruction as ASQ
import           HelVM.HelPA.Assemblers.Frontend.SblAsm.AsmParser
import           HelVM.HelPA.Assemblers.Frontend.SblAsm.Instruction

import           HelVM.HelPA.Assembler.API.Separator
import           HelVM.HelPA.Assembler.API.SourcePath
import           HelVM.HelPA.Assembler.AsmParser.Mega.Parsers            (Parser)
import           HelVM.HelPA.Assembler.IO.BusinessIO
import           HelVM.HelPA.Assembler.Value

import           HelVM.HelIO.Control.Safe

import           Data.Char                                               (isAlphaNum)
import qualified Data.Map.Strict                                         as Map
import qualified Data.Sequence                                           as Seq
import qualified Data.Set                                                as Set
import qualified Data.Text                                               as T
import           System.FilePath.Posix
import           Text.Megaparsec                                         hiding (Label, label, many, token)
import           Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer                              as L

assembleFile :: BIO m => SourcePath -> m Text
assembleFile = assembleFileWithOptions defaultSblAsmOptions

assembleFileWithOptions :: BIO m => AssemblyOptions -> SourcePath -> m Text
assembleFileWithOptions options = assembleInstructions options <=< preprocessFile

assembleText :: MonadSafe m => Text -> m Text
assembleText = assembleTextWithOptions defaultSblAsmOptions

assembleTextWithOptions :: MonadSafe m => AssemblyOptions -> Text -> m Text
assembleTextWithOptions options = assembleInstructions options <=< preprocessText

assembleAsqFile :: BIO m => SourcePath -> m Text
assembleAsqFile = emitAsqSource <=< preprocessFile

assembleAsqText :: MonadSafe m => Text -> m Text
assembleAsqText = emitAsqSource <=< preprocessText

emitAsqSource :: MonadSafe m => InstructionList -> m Text
emitAsqSource = fmap unlines . traverse renderAsqInstruction

renderAsqInstruction :: MonadSafe m => Instruction -> m Text
renderAsqInstruction (Instruction label Nothing)                          = pure $ maybe "" (<> ":") label
renderAsqInstruction (Instruction label (Just (Directive (Word values)))) = pure $ ". " <> maybe "" (<> ": ") label <> renderValues (toList values)
renderAsqInstruction (Instruction label (Just (Command "sble" values)))   = pure $ maybe "" (<> ": ") label <> renderValues values
renderAsqInstruction (Instruction _ (Just command))                       = liftError $ "Cannot emit unnormalized SblAsm command as ASQ: " <> show command

renderValues :: [IntegerValue] -> Text
renderValues = T.intercalate " " . fmap renderAsqValue

renderAsqValue :: IntegerValue -> Text
renderAsqValue (Literal value)  = toText (show value :: String)
renderAsqValue (Variable value) = T.replace "$" "?" value

assembleInstructions :: MonadSafe m => AssemblyOptions -> InstructionList -> m Text
assembleInstructions options instructions = ASQ.assembleInstructions options . join =<< traverse toASQInstructions instructions

defaultSblAsmOptions :: AssemblyOptions
defaultSblAsmOptions = AssemblyOptions defaultSeparator defaultQuestionMark False EsoLangs

toASQInstructions :: MonadSafe m => Instruction -> m [ASQ.Instruction]
toASQInstructions (Instruction label Nothing) = pure $ maybeToList $ labelInstruction <$> label
toASQInstructions (Instruction label (Just (Directive (Word values)))) = prependLabel label . ASQ.makeDataInstruction <$> traverse toASQItem (toList values)
toASQInstructions (Instruction label (Just (Command "sble" values))) = prependLabel label . ASQ.makeCodeInstruction <$> traverse toASQItem values
toASQInstructions (Instruction _ (Just command)) = liftEitherLegacy $ Left $ "Cannot pass unnormalized SblAsm command to ASQ: " <> show command

prependLabel :: Maybe Label -> ASQ.Instruction -> [ASQ.Instruction]
prependLabel label instruction = maybeToList (labelInstruction <$> label) <> [instruction]

labelInstruction :: Label -> ASQ.Instruction
labelInstruction = ASQ.makeDataInstruction . one . ASQ.ItemLabel

toASQItem :: MonadSafe m => IntegerValue -> m ASQ.Item
toASQItem = fmap ASQ.ItemExpression . toASQExpression

toASQExpression :: MonadSafe m => IntegerValue -> m ASQ.Expression
toASQExpression (Literal value)  = pure $ ASQ.makeExpressionFromInteger value
toASQExpression (Variable value) = parseExpressionText $ T.replace "$" "?" value

preprocessFile :: BIO m => SourcePath -> m InstructionList
preprocessFile sourcePath = preprocessInstructions =<< loadSource [] (normalise $ filePath sourcePath)

preprocessText :: MonadSafe m => Text -> m InstructionList
preprocessText = preprocessInstructions <=< parseAssemblyText

preprocessInstructions :: MonadSafe m => InstructionList -> m InstructionList
preprocessInstructions = liftEitherLegacy . either (Left . toString) Right . preprocess

----

type SymbolValues = Map.Map Identifier Integer
type MacroTable = Map.Map Identifier MacroDefinition

data MacroDefinition = MacroDefinition (Seq.Seq Identifier) InstructionList

data ConditionalFrame = ConditionalFrame Bool Bool Bool

data ConditionalState = ConditionalState [ConditionalFrame] SymbolValues (Seq.Seq Instruction)

data MacroState = MacroState MacroTable (Seq.Seq Instruction) (Maybe MacroBuilder)

data MacroBuilder = MacroBuilder Identifier (Seq.Seq Identifier) (Seq.Seq Instruction)

preprocess :: InstructionList -> Either Text InstructionList
preprocess instructions = normalizeExpanded $ expandCollected $ collectAfterConditionals $ filterConditionals instructions

collectAfterConditionals :: Either Text (InstructionList, SymbolValues) -> Either Text (MacroTable, InstructionList)
collectAfterConditionals (Left errorMessage) = Left errorMessage
collectAfterConditionals (Right (instructions, _))
  | any isInclude instructions = Left "Cannot preprocess .include without a source file path"
  | otherwise = collectMacros instructions

isInclude :: Instruction -> Bool
isInclude (Instruction _ (Just (Directive (Include _)))) = True
isInclude _                                              = False

expandCollected :: Either Text (MacroTable, InstructionList) -> Either Text InstructionList
expandCollected (Left errorMessage)            = Left errorMessage
expandCollected (Right (macros, instructions)) = expandMacros macros instructions

normalizeExpanded :: Either Text InstructionList -> Either Text InstructionList
normalizeExpanded (Left errorMessage)  = Left errorMessage
normalizeExpanded (Right instructions) = normalizeProgram instructions

normalizeProgram :: InstructionList -> Either Text InstructionList
normalizeProgram instructions = normalizeWithConstants instructions =<< collectConstants instructions

collectConstants :: InstructionList -> Either Text (Map.Map Identifier Integer)
collectConstants = foldl' collectConstant (Right Map.empty)

collectConstant :: Either Text (Map.Map Identifier Integer) -> Instruction -> Either Text (Map.Map Identifier Integer)
collectConstant (Left errorMessage) _ = Left errorMessage
collectConstant (Right constants) (Instruction _ (Just (Directive (Equ name value))))
  | Map.member name constants = Left $ "Symbol already exists: " <> name
  | otherwise = Right $ Map.insert name value constants
collectConstant constants _ = constants

normalizeWithConstants :: InstructionList -> Map.Map Identifier Integer -> Either Text InstructionList
normalizeWithConstants instructions constants = normalizeWithLabels constants instructions =<< validateLabels instructions

validateLabels :: InstructionList -> Either Text (Set.Set Identifier)
validateLabels = foldl' addLabel (Right Set.empty) . mapMaybe instructionLabel

addLabel :: Either Text (Set.Set Identifier) -> Identifier -> Either Text (Set.Set Identifier)
addLabel (Left errorMessage) _ = Left errorMessage
addLabel (Right labelSet) label
  | Set.member label labelSet = Left $ "Symbol already exists: " <> label
  | otherwise = Right $ Set.insert label labelSet

normalizeWithLabels :: Map.Map Identifier Integer -> InstructionList -> Set.Set Identifier -> Either Text InstructionList
normalizeWithLabels constants instructions labelSet
  | any (`Map.member` constants) (Set.toList labelSet) = Left "Symbol already exists"
  | otherwise = appendLiteralPool constants labelSet . concat =<< traverse (lowerInstruction $ Map.map Literal constants) instructions

lowerInstruction :: Map.Map Identifier IntegerValue -> Instruction -> Either Text InstructionList
lowerInstruction _ instruction@(Instruction _ Nothing) = Right [instruction]
lowerInstruction _ (Instruction _ (Just (Directive (Equ _ _)))) = Right []
lowerInstruction constants (Instruction label (Just (Directive (Word values)))) = Right [Instruction label $ Just $ Directive $ Word $ fmap (substituteValue constants Map.empty) values]
lowerInstruction _ (Instruction label (Just (Directive (Ascii value)))) = emitWords label $ asciiValues value
lowerInstruction _ (Instruction label (Just (Directive (Asciiz value)))) = emitWords label $ asciiValues value <> [Literal 0]
lowerInstruction constants (Instruction label (Just (Command "sble" args))) = lowerSble label $ substituteValues constants args
lowerInstruction _ (Instruction _ (Just (Directive (RawDirective name _)))) = Left $ "Unknown directive: ." <> name
lowerInstruction _ (Instruction _ (Just (Directive directiveValue))) = Left $ "Unexpected directive after preprocessing: " <> show directiveValue
lowerInstruction _ (Instruction _ (Just (Command name _))) = Left $ "Unknown macro: " <> name
lowerInstruction _ (Instruction _ (Just (Code name _))) = Left $ "Unexpected code constructor: " <> name

emitWords :: Maybe Label -> [IntegerValue] -> Either Text InstructionList
emitWords label []                    = Right [Instruction label Nothing]
emitWords label (initialValue : rest) = Right [Instruction label $ Just $ Directive $ Word $ initialValue :| rest]

asciiValues :: String -> [IntegerValue]
asciiValues = fmap $ Literal . toInteger . ord

substituteValues :: Map.Map Identifier IntegerValue -> [IntegerValue] -> [IntegerValue]
substituteValues constants = fmap $ substituteValue constants Map.empty

lowerSble :: Maybe Label -> [IntegerValue] -> Either Text InstructionList
lowerSble label [firstOperand, secondOperand]               = Right [Instruction label $ Just $ Command "sble" [firstOperand, secondOperand, Variable "$+1"]]
lowerSble label [firstOperand, secondOperand, thirdOperand] = Right [Instruction label $ Just $ Command "sble" [firstOperand, secondOperand, thirdOperand]]
lowerSble _ _                                               = Left "sble expects two or three operands"

appendLiteralPool :: Map.Map Identifier Integer -> Set.Set Identifier -> InstructionList -> Either Text InstructionList
appendLiteralPool constants labelSet instructions = appendLiterals constants labelSet instructions $ collectLiteralValues instructions

appendLiterals :: Map.Map Identifier Integer -> Set.Set Identifier -> InstructionList -> Set.Set Integer -> Either Text InstructionList
appendLiterals constants labelSet instructions literalValues
  | any (`Set.member` labelSet) (literalSymbols literalValues) || any (`Map.member` constants) (literalSymbols literalValues) = Left "Literal pool symbol already exists"
  | otherwise = Right $ instructions <> (literalInstruction <$> Set.toAscList literalValues)

literalSymbols :: Set.Set Integer -> [Identifier]
literalSymbols = fmap literalSymbol . Set.toAscList

collectLiteralValues :: InstructionList -> Set.Set Integer
collectLiteralValues = Set.fromList . concatMap (mapMaybe literalValueFromOperand . instructionValues)

literalValueFromOperand :: IntegerValue -> Maybe Integer
literalValueFromOperand (Variable name) = literalValue name
literalValueFromOperand _               = Nothing

literalInstruction :: Integer -> Instruction
literalInstruction value = Instruction (Just $ literalSymbol value) $ Just $ Directive $ Word $ Literal value :| []

instructionValues :: Instruction -> [IntegerValue]
instructionValues (Instruction _ (Just (Command _ values)))        = values
instructionValues (Instruction _ (Just (Code _ values)))           = values
instructionValues (Instruction _ (Just (Directive (Word values)))) = toList values
instructionValues _                                                = []

loadSource :: BIO m => [FilePath] -> FilePath -> m InstructionList
loadSource = fix loadSourceStep

loadSourceStep :: BIO m => ([FilePath] -> FilePath -> m InstructionList) -> [FilePath] -> FilePath -> m InstructionList
loadSourceStep recurse stack source = resolveIncludes recurse (source : stack) source =<< (parseAssemblyText =<< wReadFile source)

resolveIncludes :: BIO m => ([FilePath] -> FilePath -> m InstructionList) -> [FilePath] -> FilePath -> InstructionList -> m InstructionList
-- ponytail: Includes are loaded before conditions, so inactive branches still need their files; a stream preprocessor is the upgrade path.
resolveIncludes recurse stack source instructions = concat <$> traverse (resolveInclude recurse stack source) instructions

resolveInclude :: BIO m => ([FilePath] -> FilePath -> m InstructionList) -> [FilePath] -> FilePath -> Instruction -> m InstructionList
resolveInclude recurse stack source (Instruction _ (Just (Directive (Include includePath)))) = resolveIncludedPath recurse stack $ resolveIncludePath source includePath
resolveInclude _ _ _ instruction = pure [instruction]

resolveIncludePath :: FilePath -> FilePath -> FilePath
resolveIncludePath _ includePath | isAbsolute includePath = normalise includePath
resolveIncludePath source includePath = normalise $ takeDirectory source </> includePath

resolveIncludedPath :: BIO m => ([FilePath] -> FilePath -> m InstructionList) -> [FilePath] -> FilePath -> m InstructionList
resolveIncludedPath recurse stack resolvedPath
  | resolvedPath `elem` stack = liftEitherLegacy $ Left $ "Cyclic include: " <> resolvedPath
  | otherwise = recurse (resolvedPath : stack) resolvedPath

filterConditionals :: InstructionList -> Either Text (InstructionList, SymbolValues)
filterConditionals instructions = finishConditionals $ foldl' conditionalStep (Right $ ConditionalState [] Map.empty Seq.empty) instructions

conditionalStep :: Either Text ConditionalState -> Instruction -> Either Text ConditionalState
conditionalStep (Left errorMessage) _ = Left errorMessage
conditionalStep (Right current@(ConditionalState _ symbols _)) instruction = maybe (keepConditionalInstruction current instruction) (applyConditionalAction current) $ conditionalAction symbols =<< instructionDirective instruction

keepConditionalInstruction :: ConditionalState -> Instruction -> Either Text ConditionalState
keepConditionalInstruction current@(ConditionalState frames symbols output) instruction
  | not $ isActive frames = Right current
  | otherwise = Right $ ConditionalState frames (addSymbol symbols instruction) (output Seq.|> instruction)

data ConditionalAction = OpenConditional Bool | ElseConditional | EndConditional

conditionalAction :: SymbolValues -> Directive -> Maybe ConditionalAction
conditionalAction symbols (Ifdef name)      = Just $ OpenConditional $ Map.member name symbols
conditionalAction symbols (Ifndef name)     = Just $ OpenConditional $ not $ Map.member name symbols
conditionalAction symbols (Ifeq name value) = Just $ OpenConditional $ Map.findWithDefault 0 name symbols == value
conditionalAction symbols (Ifne name value) = Just $ OpenConditional $ Map.findWithDefault 0 name symbols /= value
conditionalAction _ Else                    = Just ElseConditional
conditionalAction _ Endif                   = Just EndConditional
conditionalAction _ _                       = Nothing

applyConditionalAction :: ConditionalState -> ConditionalAction -> Either Text ConditionalState
applyConditionalAction (ConditionalState frames symbols output) (OpenConditional condition) = Right $ ConditionalState (ConditionalFrame (isActive frames) condition False : frames) symbols output
applyConditionalAction (ConditionalState [] _ _) ElseConditional = Left "Unexpected .else"
applyConditionalAction (ConditionalState (ConditionalFrame parent condition False : frames) symbols output) ElseConditional = Right $ ConditionalState (ConditionalFrame parent condition True : frames) symbols output
applyConditionalAction (ConditionalState (ConditionalFrame _ _ True : _) _ _) ElseConditional = Left "Duplicate .else"
applyConditionalAction (ConditionalState [] _ _) EndConditional = Left "Unexpected .endif"
applyConditionalAction (ConditionalState (_ : frames) symbols output) EndConditional = Right $ ConditionalState frames symbols output

finishConditionals :: Either Text ConditionalState -> Either Text (InstructionList, SymbolValues)
finishConditionals (Left errorMessage)                          = Left errorMessage
finishConditionals (Right (ConditionalState [] symbols output)) = Right (toList output, symbols)
finishConditionals (Right ConditionalState {})                  = Left "Missing .endif"

isActive :: [ConditionalFrame] -> Bool
isActive []                                             = True
isActive (ConditionalFrame parent condition inElse : _) = parent && (condition /= inElse)

addSymbol :: SymbolValues -> Instruction -> SymbolValues
addSymbol symbols (Instruction (Just label) _)                        = Map.insert label 0 symbols
addSymbol symbols (Instruction _ (Just (Directive (Equ name value)))) = Map.insert name value symbols
addSymbol symbols _                                                   = symbols

instructionDirective :: Instruction -> Maybe Directive
instructionDirective (Instruction _ (Just (Directive value))) = Just value
instructionDirective _                                        = Nothing

collectMacros :: InstructionList -> Either Text (MacroTable, InstructionList)
collectMacros instructions = finishMacros $ foldl' collectMacroStep (Right $ MacroState Map.empty Seq.empty Nothing) instructions

collectMacroStep :: Either Text MacroState -> Instruction -> Either Text MacroState
collectMacroStep (Left errorMessage) _ = Left errorMessage
collectMacroStep (Right (MacroState macros output Nothing)) (Instruction _ (Just (Directive (Macro name params)))) = Right $ MacroState macros output $ Just $ MacroBuilder name (Seq.fromList params) Seq.empty
collectMacroStep (Right (MacroState macros output (Just (MacroBuilder name params body)))) (Instruction _ (Just (Directive Endm)))
  | Map.member name macros = Left $ "Macro already exists: " <> name
  | otherwise = Right $ MacroState (Map.insert name (MacroDefinition params $ toList body) macros) output Nothing
collectMacroStep (Right (MacroState _ _ Nothing)) (Instruction _ (Just (Directive Endm))) = Left "Unexpected .endm"
collectMacroStep (Right (MacroState macros output Nothing)) instruction = Right $ MacroState macros (output Seq.|> instruction) Nothing
collectMacroStep (Right (MacroState macros output (Just (MacroBuilder name params body)))) instruction = Right $ MacroState macros output $ Just $ MacroBuilder name params (body Seq.|> instruction)

finishMacros :: Either Text MacroState -> Either Text (MacroTable, InstructionList)
finishMacros (Left errorMessage)                                     = Left errorMessage
finishMacros (Right (MacroState macros output Nothing))              = Right (macros, toList output)
finishMacros (Right (MacroState _ _ (Just (MacroBuilder name _ _)))) = Left $ "Missing .endm for macro: " <> name

expandMacros :: MacroTable -> InstructionList -> Either Text InstructionList
expandMacros macros instructions = concat <$> traverse (expandTop macros) (zip [0 ..] instructions)

expandTop :: MacroTable -> (Int, Instruction) -> Either Text InstructionList
expandTop macros (index, instruction) = expandOne macros ([index], [], instruction)

expandOne :: MacroTable -> ([Int], [Identifier], Instruction) -> Either Text InstructionList
expandOne macros = fix $ expandStep macros

expandStep :: MacroTable -> (([Int], [Identifier], Instruction) -> Either Text InstructionList) -> ([Int], [Identifier], Instruction) -> Either Text InstructionList
expandStep macros recurse (path, activeMacros, instruction@(Instruction _ (Just (Command name args))))
  | name == "sble" = Right [instruction]
  | otherwise = attachInvocationLabel (instructionLabel instruction) <$> maybe (Left $ "Unknown macro: " <> name) (expandMacro recurse path activeMacros name $ Seq.fromList args) (Map.lookup name macros)
expandStep _ _ (_, _, instruction) = Right [instruction]

attachInvocationLabel :: Maybe Label -> InstructionList -> InstructionList
attachInvocationLabel Nothing      = id
attachInvocationLabel (Just label) = (Instruction (Just label) Nothing :)

expandMacro :: (([Int], [Identifier], Instruction) -> Either Text InstructionList) -> [Int] -> [Identifier] -> Identifier -> Seq.Seq IntegerValue -> MacroDefinition -> Either Text InstructionList
expandMacro recurse path activeMacros name args (MacroDefinition params body)
  | name `elem` activeMacros = Left $ "Recursive macro: " <> name
  | Seq.length params /= Seq.length args = Left $ "Wrong number of arguments for macro: " <> name
  | otherwise = concat <$> traverse (expandMacroBody recurse path (name : activeMacros)) (zip [0 ..] $ substituteMacro path (toList params) (toList args) body)

expandMacroBody :: (([Int], [Identifier], Instruction) -> Either Text InstructionList) -> [Int] -> [Identifier] -> (Int, Instruction) -> Either Text InstructionList
expandMacroBody recurse path activeMacros (index, instruction) = recurse (path <> [index], activeMacros, instruction)

substituteMacro :: [Int] -> [Identifier] -> [IntegerValue] -> InstructionList -> InstructionList
substituteMacro path params args body = substituteInstructions (Map.fromList $ zip params args) (localLabels path body) body

localLabels :: [Int] -> InstructionList -> Map.Map Identifier Identifier
localLabels path instructions = Map.fromList $ localLabel (macroPrefix path) <$> labels instructions

localLabel :: Identifier -> Identifier -> (Identifier, Identifier)
localLabel prefix label = (label, prefix <> label)

labels :: InstructionList -> [Identifier]
labels = mapMaybe instructionLabel

instructionLabel :: Instruction -> Maybe Identifier
instructionLabel (Instruction label _) = label

macroPrefix :: [Int] -> Identifier
macroPrefix = ("__macro_" <>) . (<> "__") . T.intercalate "_" . fmap renderIndex

renderIndex :: Int -> Text
renderIndex = toText . (show :: Int -> String)

substituteInstructions :: Map.Map Identifier IntegerValue -> Map.Map Identifier Identifier -> InstructionList -> InstructionList
substituteInstructions parameters names = fmap $ substituteInstruction parameters names

substituteInstruction :: Map.Map Identifier IntegerValue -> Map.Map Identifier Identifier -> Instruction -> Instruction
substituteInstruction parameters names (Instruction label command) = Instruction (renameLabel names <$> label) (substituteCommand parameters names <$> command)

renameLabel :: Map.Map Identifier Identifier -> Identifier -> Identifier
renameLabel names label = Map.findWithDefault label label names

substituteCommand :: Map.Map Identifier IntegerValue -> Map.Map Identifier Identifier -> Command -> Command
substituteCommand parameters names (Command name args)        = Command name $ fmap (substituteValue parameters names) args
substituteCommand parameters names (Code name args)           = Code name $ fmap (substituteValue parameters names) args
substituteCommand parameters names (Directive directiveValue) = Directive $ substituteDirective parameters names directiveValue

substituteDirective :: Map.Map Identifier IntegerValue -> Map.Map Identifier Identifier -> Directive -> Directive
substituteDirective parameters names (Word values)            = Word $ fmap (substituteValue parameters names) values
substituteDirective parameters names (RawDirective name args) = RawDirective name $ fmap (substituteText parameters names) args
substituteDirective _ _ directiveValue                        = directiveValue

substituteValue :: Map.Map Identifier IntegerValue -> Map.Map Identifier Identifier -> IntegerValue -> IntegerValue
substituteValue _ _ value@(Literal _)             = value
substituteValue parameters names (Variable value) = Variable $ substituteText parameters names value

substituteText :: Map.Map Identifier IntegerValue -> Map.Map Identifier Identifier -> Text -> Text
substituteText parameters names value = either (const value) T.concat $ runParser (many $ substitutePart parameters names) "macro substitution" value

substitutePart :: Map.Map Identifier IntegerValue -> Map.Map Identifier Identifier -> Parser Text
substitutePart parameters names = (literalSymbol <$> try literalReferenceParser) <|> (substituteToken parameters names <$> try substitutionToken) <|> (one <$> anySingle)

literalReferenceParser :: Parser Integer
literalReferenceParser = char '#' *> L.signed pass L.decimal <* notFollowedBy (satisfy isTokenContinuation)

substitutionToken :: Parser Text
substitutionToken = T.cons <$> (letterChar <|> oneOf ("_$" :: String)) <*> takeWhileP Nothing isTokenContinuation

isTokenContinuation :: Char -> Bool
isTokenContinuation character = isAlphaNum character || character `elem` ("_:$" :: String)

substituteToken :: Map.Map Identifier IntegerValue -> Map.Map Identifier Identifier -> Identifier -> Text
substituteToken parameters names token = maybe (Map.findWithDefault token token names) renderValue $ Map.lookup token parameters

renderValue :: IntegerValue -> Text
renderValue (Literal value)  = toText (show value :: String)
renderValue (Variable value) = value
