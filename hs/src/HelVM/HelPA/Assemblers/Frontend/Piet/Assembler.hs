module HelVM.HelPA.Assemblers.Frontend.Piet.Assembler (
  assembleFile,
  assembleFileP3,
  assembleText,
  assembleTextP3,
  compileInstructions,
  compileInstructionsP3,
) where

import           HelVM.HelPA.Assemblers.Frontend.Piet.AsmParser
import           HelVM.HelPA.Assemblers.Frontend.Piet.Instruction
import           HelVM.HelPA.Assemblers.Frontend.Piet.Layout
import           HelVM.HelPA.Assemblers.Frontend.Piet.Ppm

import           HelVM.HelPA.Assembler.API.SourcePath
import           HelVM.HelPA.Assembler.IO.BusinessIO
import           HelVM.HelPA.Assembler.Macro
import           HelVM.HelPA.Assembler.Value

import           HelVM.HelIO.Control.Safe

import           Control.Monad                                    (foldM)
import qualified Data.ByteString                                  as ByteString
import qualified Data.Map.Strict                                  as Map
import           Data.Sequence                                    (ViewR (..))
import qualified Data.Sequence                                    as Seq

assembleFile :: BIO m => SourcePath -> m ByteString.ByteString
assembleFile sourcePath = assembleText =<< wReadFile (filePath sourcePath)

assembleFileP3 :: BIO m => SourcePath -> m ByteString.ByteString
assembleFileP3 sourcePath = assembleTextP3 =<< wReadFile (filePath sourcePath)

assembleText :: MonadSafe m => Text -> m ByteString.ByteString
assembleText source = either liftError pure . compileInstructions =<< parseAssemblyText source

assembleTextP3 :: MonadSafe m => Text -> m ByteString.ByteString
assembleTextP3 source = either liftError pure . compileInstructionsP3 =<< parseAssemblyText source

compileInstructions :: InstructionList -> Either Text ByteString.ByteString
compileInstructions = compileImage <=< compileTracks <=< expandMacros

compileInstructionsP3 :: InstructionList -> Either Text ByteString.ByteString
compileInstructionsP3 = compileImageP3 <=< compileTracks <=< expandMacros

compileImage :: [[LayoutItem]] -> Either Text ByteString.ByteString
compileImage = either (Left . show) (Right . renderPpm) . layoutAndLinkTracks

compileImageP3 :: [[LayoutItem]] -> Either Text ByteString.ByteString
compileImageP3 = either (Left . show) (Right . renderPpmP3) . layoutAndLinkTracks

expandMacros :: InstructionList -> Either Text [MicroInstruction]
expandMacros instructions = expandMacroBody expandMacro (macroDefinitions instructions) [] instructions

macroDefinitions :: InstructionList -> Map.Map Identifier [Instruction]
macroDefinitions instructions = Map.fromList [(name, body) | Def [] name body <- instructions]

expandMacro :: Map.Map Identifier [Instruction] -> [Identifier] -> Instruction -> Either Text [MicroInstruction]
expandMacro = fix expandMacroStep

expandMacroStep :: (Map.Map Identifier [Instruction] -> [Identifier] -> Instruction -> Either Text [MicroInstruction]) -> Map.Map Identifier [Instruction] -> [Identifier] -> Instruction -> Either Text [MicroInstruction]
expandMacroStep _ _ _ (Micro instruction) = Right [instruction]
expandMacroStep _ _ _ (Def {}) = Right []
expandMacroStep self definitions stack (Call args name)
  | not (null args) = Left ("Piet macros do not accept arguments: " <> name)
  | name `elem` stack = Left ("Recursive Piet macro: " <> name)
  | otherwise = maybe (Left ("Undefined Piet macro: " <> name)) (expandMacroBody self definitions (name : stack)) (Map.lookup name definitions)

expandMacroBody :: (Map.Map Identifier [Instruction] -> [Identifier] -> Instruction -> Either Text [MicroInstruction]) -> Map.Map Identifier [Instruction] -> [Identifier] -> [Instruction] -> Either Text [MicroInstruction]
expandMacroBody expand definitions stack = fmap concat . traverse (expand definitions stack)

compileTracks :: [MicroInstruction] -> Either Text [[LayoutItem]]
compileTracks instructions = toList <$> traverse (compileIndexed trackCount) indexedTracks where
  tracks = Seq.fromList (splitTracks instructions)
  trackCount = Seq.length tracks
  indexedTracks = Seq.mapWithIndex indexedTrack tracks
  compileIndexed totalTrackCount (trackIndex, track) = compileTrack (trackReservations trackIndex totalTrackCount) track

indexedTrack :: Int -> [a] -> (Int, [a])
indexedTrack index track = (index, track)

trackReservations :: Int -> Int -> [LayoutItem]
trackReservations 0 trackCount
  | trackCount > 1 = [ReserveLabel ("_track_" <> show index) | index <- [0 .. trackCount - 1]]
  | otherwise = []
trackReservations _ trackCount
  | trackCount > 1 = [ReserveLabel "_track_0"]
  | otherwise = []

splitTracks :: [MicroInstruction] -> [[MicroInstruction]]
splitTracks []                   = [[]]
splitTracks instructions@(_ : _) = foldr splitTrackOne [] instructions

splitTrackOne :: MicroInstruction -> [[MicroInstruction]] -> [[MicroInstruction]]
splitTrackOne (Directive Track) tracks     = [] : tracks
splitTrackOne instruction (current : rest) = (instruction : current) : rest
splitTrackOne instruction []               = [[instruction]]

compileTrack :: [LayoutItem] -> [MicroInstruction] -> Either Text [LayoutItem]
compileTrack reservations = foldM compileInstruction ([CommandRow Ext 1] <> reservations <> [CommandRow Ext 1])

compileInstruction :: [LayoutItem] -> MicroInstruction -> Either Text [LayoutItem]
compileInstruction items (Command command)     = Right (items <> [CommandRow command 1])
compileInstruction items (Directive directive) = compileDirective items directive

compileDirective :: [LayoutItem] -> Directive -> Either Text [LayoutItem]
compileDirective items (Label label) = Right (items <> [MarkLabel (naturalValueName label), CommandRow Ext 1])
compileDirective items Halt = Right (items <> [SolidColourRow 19 1, RawColourRow (Seq.fromList [0, 18, 19]), RawColourRow (Seq.fromList [0, 19, 19]), RawColourRow (Seq.fromList [0, 18, 18]), SolidColourRow 18 1])
compileDirective items (Branch delay condition target) = compileBranch items delay condition target
compileDirective items (BranchTable targets) = Right (items <> concatMap branchTableItems targets <> [CommandRow Pop 1])
compileDirective items (PushInteger value) = pushInteger items value
compileDirective items (PushString value) = pushString items value
compileDirective items (Print value) = printString items value
compileDirective items Track = Right items

compileBranch :: [LayoutItem] -> Maybe Command -> Maybe BranchCondition -> BranchLabel -> Either Text [LayoutItem]
compileBranch items delay Nothing target = Right (items <> [CommandRow Push 1, BranchRow target 1 delay, SolidColourRow 18 1])
compileBranch items delay (Just BGT) target = Right (items <> [CommandRow Gt 1, BranchRow target 1 delay, SolidColourRow 19 1, CommandRow Ext 1])
compileBranch items delay (Just BLE) target = Right (items <> [CommandRow Gt 1, CommandRow Not 1, BranchRow target 1 delay, SolidColourRow 19 1, CommandRow Ext 1])
compileBranch items delay (Just BZ) target = Right (items <> [CommandRow Not 1, BranchRow target 1 delay, SolidColourRow 19 1, CommandRow Ext 1])
compileBranch items delay (Just BNZ) target = Right (items <> [CommandRow Not 1, CommandRow Not 1, BranchRow target 1 delay, SolidColourRow 19 1, CommandRow Ext 1])

branchTableItems :: BranchLabel -> [LayoutItem]
branchTableItems target = [CommandRow Dup 1, CommandRow Not 1, BranchRow target 1 (Just Pop), CommandRow Push 1, CommandRow Sub 1]

-- ponytail: direct character output is larger than the Perl loop for long strings; add loop generation if image size becomes a bottleneck.
printString :: [LayoutItem] -> Text -> Either Text [LayoutItem]
printString items = foldM printCharacter items . toString where
  printCharacter currentItems character = (<> [CommandRow Out 1]) <$> pushInteger currentItems (toInteger (ord character))

pushString :: [LayoutItem] -> Text -> Either Text [LayoutItem]
-- ponytail: pushes each character as an absolute value; the Perl delta/S encoding is smaller, so add it if output image size becomes a constraint.
pushString items value = (pushInteger <*> pure (toInteger (Seq.length characters))) =<< foldM pushInteger items (map (toInteger . ord) (toList (Seq.reverse characters))) where
  characters = Seq.fromList (toString value)

pushInteger :: [LayoutItem] -> Integer -> Either Text [LayoutItem]
pushInteger = fix pushIntegerStep

pushIntegerStep :: ([LayoutItem] -> Integer -> Either Text [LayoutItem]) -> [LayoutItem] -> Integer -> Either Text [LayoutItem]
pushIntegerStep _ items 0 = Right (items <> [CommandRow Push 1, CommandRow Not 1])
pushIntegerStep self items value
  | value < 0 = (<> [CommandRow Sub 1]) <$> ((self <*> pure (negate value)) =<< self items 0)
  | value <= 16 = (<> [CommandRow Push 1]) <$> widenPrevious items (fromInteger value)
  | value `mod` 16 == 0 = (<> [CommandRow Mul 1]) <$> ((self <*> pure (value `div` 16)) . (<> [CommandRow Push 1]) =<< widenPrevious items 16)
  | otherwise = (<> [CommandRow Add 1]) <$> ((self <*> pure (value - remainder)) . (<> [CommandRow Push 1]) =<< widenPrevious items (fromInteger remainder))
  where
    remainder = value `mod` 16

widenPrevious :: [LayoutItem] -> Int -> Either Text [LayoutItem]
widenPrevious items = widenPreviousRow (Seq.viewr (Seq.fromList items))

widenPreviousRow :: ViewR LayoutItem -> Int -> Either Text [LayoutItem]
widenPreviousRow EmptyR _                                = Left "Cannot encode Piet integer without a preceding colour row"
widenPreviousRow (rest :> CommandRow command _) width    = Right (toList rest <> [CommandRow command width])
widenPreviousRow (rest :> SolidColourRow colour _) width = Right (toList rest <> [SolidColourRow colour width])
widenPreviousRow _ _                                     = Left "Cannot widen the previous Piet row to encode an integer"

naturalValueName :: NaturalValue -> Text
naturalValueName (Literal number) = show number
naturalValueName (Variable name)  = name
