module HelVM.HelPA.Assemblers.Frontend.Piet.Layout (
  LayoutItem (..),
  LayoutError (..),
  PietRow,
  TrackRows,
  layoutTrack,
  linkTracks,
  layoutAndLinkTracks,
) where

import           HelVM.HelPA.Assemblers.Frontend.Piet.Instruction

import           Control.Monad                                    (foldM)
import qualified Data.Map.Strict                                  as Map
import           Data.Sequence                                    ((|>))
import qualified Data.Sequence                                    as Seq

data LayoutItem
  = CommandRow !Command !Int
  | RawColourRow !(Seq.Seq Int)
  | SolidColourRow !Int !Int
  | ReserveLabel !Text
  | MarkLabel !Text
  | BranchRow !BranchLabel !Int !(Maybe Command)
  | CompiledBranchRow !BranchLabel !(Seq.Seq Int)
  deriving stock (Eq, Show)

data LayoutError
  = InvalidRowWidth !Int
  | InvalidColour !Int
  | UndefinedBranchTarget !BranchLabel
  | ForwardBranchTooWide !Int
  | TrackRowsMustBeRectangular
  | TrackLinkMarginTooSmall !Int !Int
  deriving stock (Eq, Show)

type PietRow = Seq.Seq Int
type TrackRows = Seq.Seq PietRow
data LinkState = LinkState { linkRootRows :: !TrackRows, linkedTracks :: !(Seq.Seq TrackRows), nextTrackOffset :: !Int, linkedTotalHeight :: !Int }
data CollisionResult = CollisionResult { collisionRootRows :: !TrackRows, collisionTrackRows :: !TrackRows, collisionOffset :: !Int, collisionHeight :: !Int, collisionTotalHeight :: !Int }

layoutAndLinkTracks :: [[LayoutItem]] -> Either LayoutError (Seq.Seq TrackRows)
layoutAndLinkTracks = linkTracks . Seq.fromList <=< traverse layoutTrack

linkTracks :: Seq.Seq TrackRows -> Either LayoutError (Seq.Seq TrackRows)
linkTracks = linkPreparedTracks <=< validateTrackRows

layoutTrack :: [LayoutItem] -> Either LayoutError TrackRows
layoutTrack = buildTrackRows <=< validateItems

labelWidth :: Int
labelWidth = 3

-- ponytail: row-list appends are quadratic for very large assemblies; switch the accumulator to Seq if this becomes a measured bottleneck.
buildTrackRows :: [LayoutItem] -> Either LayoutError TrackRows
buildTrackRows items = padTrackRows labels contentWidth . snd <$> foldl' (step labelIndices labels contentWidth totalWidth) (Right ((0, 0), Seq.empty)) items where
  labels = Seq.fromList (ordNub (concatMap itemLabels items))
  labelIndices = Map.fromList (zip (toList labels) [0 ..])
  contentWidth = foldl' max 8 (map itemWidth items) + 1
  totalWidth = contentWidth + labelWidth * Seq.length labels + 1

padTrackRows :: Seq.Seq Text -> Int -> TrackRows -> TrackRows
padTrackRows labels contentWidth rows = rows <> Seq.replicate (max 0 (26 - Seq.length rows)) paddingRow where
  paddingRow = Seq.fromList ([18] <> concatMap labelPadding (toList labels) <> replicate (contentWidth - 1) 18 <> [19])

labelPadding :: Text -> [Int]
labelPadding _ = [18, 19, 18]

validateItems :: [LayoutItem] -> Either LayoutError [LayoutItem]
validateItems = traverse validateAndKeep

validateAndKeep :: LayoutItem -> Either LayoutError LayoutItem
validateAndKeep item = item <$ validateItem item

validateItem :: LayoutItem -> Either LayoutError ()
validateItem (CommandRow _ width)          = validateWidth width
validateItem (RawColourRow colours)        = traverse_ validateColour colours
validateItem (SolidColourRow colour width) = validateWidth width >> validateColour colour
validateItem (ReserveLabel _)              = pass
validateItem (MarkLabel _)                 = pass
validateItem (BranchRow _ width _)         = validateWidth width
validateItem (CompiledBranchRow _ colours) = traverse_ validateColour colours

validateWidth :: Int -> Either LayoutError ()
validateWidth width
  | width < 1 = Left (InvalidRowWidth width)
  | otherwise = pass

validateColour :: Int -> Either LayoutError ()
validateColour colour
  | colour < 0 || colour > 19 = Left (InvalidColour colour)
  | otherwise = pass

itemWidth :: LayoutItem -> Int
itemWidth (CommandRow _ width)          = width
itemWidth (RawColourRow colours)        = Seq.length colours
itemWidth (SolidColourRow _ width)      = width
itemWidth (ReserveLabel _)              = 0
itemWidth (MarkLabel _)                 = 0
itemWidth (BranchRow _ width _)         = width
itemWidth (CompiledBranchRow _ colours) = Seq.length colours

itemLabels :: LayoutItem -> [Text]
itemLabels (MarkLabel label)    = [label]
itemLabels (ReserveLabel label) = [label]
itemLabels _                    = []

step :: Map.Map Text Int -> Seq.Seq Text -> Int -> Int -> Either LayoutError ((Int, Int), TrackRows) -> LayoutItem -> Either LayoutError ((Int, Int), TrackRows)
step _ _ _ _ (Left err) _ = Left err
step _ labels _ totalWidth (Right (hueLight, rows)) (CommandRow command width) = appendCommandRow labels totalWidth hueLight rows command width
step _ labels contentWidth totalWidth (Right (hueLight, rows)) (RawColourRow colours) = Right (hueLight, rows |> contentRow totalWidth labels (Seq.take contentWidth colours))
step _ labels _ totalWidth (Right (hueLight, rows)) (SolidColourRow colour width) = Right (hueLight, rows |> contentRow totalWidth labels (Seq.replicate width colour))
step _ _ _ _ (Right currentState) (ReserveLabel _) = Right currentState
step labelIndices labels _ totalWidth (Right (hueLight, rows)) (MarkLabel name) = appendMarkLabel labelIndices labels totalWidth hueLight rows name
step labelIndices labels _ totalWidth (Right (hueLight, rows)) (BranchRow target width delay) = appendBranch labelIndices labels totalWidth hueLight rows target width delay
step labelIndices labels _ totalWidth (Right (hueLight, rows)) (CompiledBranchRow target colours) = appendCompiledBranch labelIndices labels totalWidth hueLight rows target colours

contentRow :: Int -> Seq.Seq Text -> Seq.Seq Int -> PietRow
contentRow totalWidth labels colours = Seq.fromList ([18] <> concatMap labelPadding (toList labels) <> replicate (max 0 (contentWidth - Seq.length colours)) 18) <> colours where
  contentWidth = totalWidth - labelWidth * Seq.length labels - 1

appendCommandRow :: Seq.Seq Text -> Int -> (Int, Int) -> TrackRows -> Command -> Int -> Either LayoutError ((Int, Int), TrackRows)
appendCommandRow labels totalWidth hueLight rows command width = Right (next, rows |> contentRow totalWidth labels (Seq.replicate width (colourIndex next))) where
  next = nextColour hueLight command

appendMarkLabel :: Map.Map Text Int -> Seq.Seq Text -> Int -> (Int, Int) -> TrackRows -> Text -> Either LayoutError ((Int, Int), TrackRows)
appendMarkLabel labelIndices labels totalWidth hueLight rows name = maybe (Left (UndefinedBranchTarget (BLIdentifier name))) (appendLabelRow labels totalWidth hueLight rows) (Map.lookup name labelIndices)

appendLabelRow :: Seq.Seq Text -> Int -> (Int, Int) -> TrackRows -> Int -> Either LayoutError ((Int, Int), TrackRows)
appendLabelRow labels totalWidth hueLight rows labelIndex = Right (hueLight, rows |> labelRow labels totalWidth (colourIndex hueLight) labelIndex)

labelRow :: Seq.Seq Text -> Int -> Int -> Int -> PietRow
labelRow labels totalWidth marker labelIndex = paintLabelMarker marker (labelPixels start) (paintLabelBackground marker (labelWidth * Seq.length labels) (blankTrackRow labels totalWidth) [start .. totalWidth - 1]) where
  start = labelStart labelIndex
  labelPixels index = [index .. index + labelWidth - 1]
  labelStart index = index * labelWidth + 1

paintLabelMarker :: Int -> [Int] -> PietRow -> PietRow
paintLabelMarker marker indices row = foldl' (paintCell marker) row indices

paintLabelBackground :: Int -> Int -> PietRow -> [Int] -> PietRow
paintLabelBackground marker maxIndex = foldl' (paintLabelCell marker maxIndex)

paintLabelCell :: Int -> Int -> PietRow -> Int -> PietRow
paintLabelCell marker maxIndex row index = replaceAt index (labelCell marker maxIndex index) row

labelCell :: Int -> Int -> Int -> Int
labelCell marker maxIndex index
  | (index + 1) `mod` labelWidth == 0 && index <= maxIndex = marker
  | otherwise = 19

paintCell :: Int -> PietRow -> Int -> PietRow
paintCell colour row index = replaceAt index colour row

appendBranch :: Map.Map Text Int -> Seq.Seq Text -> Int -> (Int, Int) -> TrackRows -> BranchLabel -> Int -> Maybe Command -> Either LayoutError ((Int, Int), TrackRows)
appendBranch labelIndices labels totalWidth hueLight rows target width delay = maybe (Left (UndefinedBranchTarget target)) (appendBranchRow labels totalWidth hueLight rows target width delay) (Map.lookup (branchName target) labelIndices)

appendBranchRow :: Seq.Seq Text -> Int -> (Int, Int) -> TrackRows -> BranchLabel -> Int -> Maybe Command -> Int -> Either LayoutError ((Int, Int), TrackRows)
appendBranchRow labels totalWidth hueLight rows target width delay labelIndex
  | isForward target && width >= 3 = Left (ForwardBranchTooWide width)
  | otherwise = Right (next, rows |> branchRow labels totalWidth hueLight target labelIndex width delay) where
  next = nextColour hueLight Ptr

branchRow :: Seq.Seq Text -> Int -> (Int, Int) -> BranchLabel -> Int -> Int -> Maybe Command -> PietRow
branchRow labels totalWidth hueLight target labelIndex width delay = patchForwardBranch target width totalWidth labelStart (branchStripe labels (colourIndex hueLight) labelIndex baseRow) where
  labelStart = labelIndex * labelWidth + 1
  commandState = nextColour hueLight Ptr
  commandRow = fillRight totalWidth width (colourIndex commandState) (blankTrackRow labels totalWidth)
  delayRow = delayColour totalWidth width commandState delay commandRow
  baseRow = delayRow

delayColour :: Int -> Int -> (Int, Int) -> Maybe Command -> PietRow -> PietRow
delayColour _ _ _ Nothing row                               = row
delayColour totalWidth width colourState (Just command) row = replaceAt (totalWidth - width - 1) (colourIndex (nextColour colourState command)) row

branchStripe :: Seq.Seq Text -> Int -> Int -> PietRow -> PietRow
branchStripe labels marker labelIndex row = paintLabelBackground marker (labelWidth * Seq.length labels) row [labelIndex * labelWidth + 2 .. Seq.length row - 1]

blankTrackRow :: Seq.Seq Text -> Int -> PietRow
blankTrackRow labels totalWidth = Seq.fromList ([18] <> concatMap labelPadding (toList labels) <> replicate contentWidth 18) where
  contentWidth = totalWidth - labelWidth * Seq.length labels - 1

fillRight :: Int -> Int -> Int -> PietRow -> PietRow
fillRight totalWidth width colour row = foldl' (paintCell colour) row [totalWidth - 1, totalWidth - 2 .. totalWidth - width]

patchForwardBranch :: BranchLabel -> Int -> Int -> Int -> PietRow -> PietRow
patchForwardBranch target width totalWidth labelStart row
  | isBackward target = row
  | otherwise = replaceForwardCells (labelStart + 1) (colourIndex (nextColour (0, 0) Ptr)) (totalWidth - width - 3) row

replaceForwardCells :: Int -> Int -> Int -> PietRow -> PietRow
replaceForwardCells pointerIndex pointerColour firstZero row = foldl' applyCell row [(pointerIndex, pointerColour), (pointerIndex + 1, 0), (firstZero, 0), (firstZero - 1, 0), (firstZero - 2, 0), (firstZero - 3, colourIndex (nextColour (0, 0) Push))]

applyCell :: PietRow -> (Int, Int) -> PietRow
applyCell row (index, colour) = replaceAt index colour row

appendCompiledBranch :: Map.Map Text Int -> Seq.Seq Text -> Int -> (Int, Int) -> TrackRows -> BranchLabel -> Seq.Seq Int -> Either LayoutError ((Int, Int), TrackRows)
appendCompiledBranch labelIndices labels totalWidth hueLight rows target colours = maybe (Left (UndefinedBranchTarget target)) (appendCompiledBranchRow labels totalWidth hueLight rows target colours) (Map.lookup (branchName target) labelIndices)

appendCompiledBranchRow :: Seq.Seq Text -> Int -> (Int, Int) -> TrackRows -> BranchLabel -> Seq.Seq Int -> Int -> Either LayoutError ((Int, Int), TrackRows)
appendCompiledBranchRow labels totalWidth hueLight rows target colours labelIndex
  | isForward target && Seq.length colours >= 10 = Left (ForwardBranchTooWide (Seq.length colours))
  | otherwise = Right (hueLight, rows |> compiledBranchRow labels totalWidth hueLight target labelIndex colours)

compiledBranchRow :: Seq.Seq Text -> Int -> (Int, Int) -> BranchLabel -> Int -> Seq.Seq Int -> PietRow
compiledBranchRow labels totalWidth hueLight target labelIndex colours = patchCompiledForward target width totalWidth labelStart (branchStripe labels (colourIndex hueLight) labelIndex (fillColourSequence totalWidth colours (blankTrackRow labels totalWidth))) where
  width = Seq.length colours
  labelStart = labelIndex * labelWidth + 1

patchCompiledForward :: BranchLabel -> Int -> Int -> Int -> PietRow -> PietRow
patchCompiledForward target width totalWidth labelStart row
  | isBackward target = row
  | otherwise = replaceCompiledForwardCells (labelStart + 1) (colourIndex (nextColour (0, 0) Ptr)) (totalWidth - width - 12) row

replaceCompiledForwardCells :: Int -> Int -> Int -> PietRow -> PietRow
replaceCompiledForwardCells pointerIndex pointerColour firstZero row = foldl' applyCell row [(pointerIndex, pointerColour), (pointerIndex + 1, 0), (firstZero, 0), (firstZero - 1, 0), (firstZero - 2, 0), (firstZero - 3, colourIndex (nextColour (0, 0) Push))]

fillColourSequence :: Int -> Seq.Seq Int -> PietRow -> PietRow
fillColourSequence totalWidth colours row = foldl' applyCell row (zip [totalWidth - 1, totalWidth - 2 .. totalWidth - Seq.length colours] (toList colours))

branchName :: BranchLabel -> Text
branchName (BLIdentifier name)  = name
branchName (BLNatural _ number) = show number

isBackward :: BranchLabel -> Bool
isBackward (BLIdentifier _)             = True
isBackward (BLNatural (Just Forward) _) = False
isBackward (BLNatural _ _)              = True

isForward :: BranchLabel -> Bool
isForward = not . isBackward

colourIndex :: (Int, Int) -> Int
colourIndex (hue, lightness) = lightness * 6 + hue

nextColour :: (Int, Int) -> Command -> (Int, Int)
nextColour (hue, lightness) command = ((hue + index `div` 3) `mod` 6, (lightness + index `mod` 3) `mod` 3) where
  index = commandIndex command

commandIndex :: Command -> Int
commandIndex Ext    = 0
commandIndex Push   = 1
commandIndex Pop    = 2
commandIndex Add    = 3
commandIndex Sub    = 4
commandIndex Mul    = 5
commandIndex Div    = 6
commandIndex Mod    = 7
commandIndex Not    = 8
commandIndex Gt     = 9
commandIndex Ptr    = 10
commandIndex Switch = 11
commandIndex Dup    = 12
commandIndex Roll   = 13
commandIndex InN    = 14
commandIndex In     = 15
commandIndex OutN   = 16
commandIndex Out    = 17

replaceAt :: Int -> a -> Seq.Seq a -> Seq.Seq a
replaceAt index value values
  | index < 0 = values
  | otherwise = maybe values (const (Seq.update index value values)) (Seq.lookup index values)

validateTrackRows :: Seq.Seq TrackRows -> Either LayoutError (Seq.Seq TrackRows)
validateTrackRows tracks = tracks <$ traverse_ checkRectangular tracks

checkRectangular :: TrackRows -> Either LayoutError ()
checkRectangular rows = whenJust (Seq.lookup 0 rows) (checkFollowingRows (Seq.drop 1 rows))

checkFollowingRows :: TrackRows -> PietRow -> Either LayoutError ()
checkFollowingRows rows firstRow
  | all (hasWidth (Seq.length firstRow)) rows = pass
  | otherwise = Left TrackRowsMustBeRectangular

hasWidth :: Int -> PietRow -> Bool
hasWidth width = (== width) . Seq.length

linkPreparedTracks :: Seq.Seq TrackRows -> Either LayoutError (Seq.Seq TrackRows)
linkPreparedTracks tracks
  | Seq.null tracks = Right Seq.empty
  | Seq.length tracks == 1 = Right tracks
  | otherwise = maybe (Right Seq.empty) (linkTracksWithTracks (Seq.drop 1 tracks)) (Seq.lookup 0 tracks)

linkTracksWithTracks :: Seq.Seq TrackRows -> TrackRows -> Either LayoutError (Seq.Seq TrackRows)
linkTracksWithTracks tracks root = linkTracksWithMargin root tracks

linkTracksWithMargin :: TrackRows -> Seq.Seq TrackRows -> Either LayoutError (Seq.Seq TrackRows)
linkTracksWithMargin root tracks
  | rootWidth < requiredMargin = Left (TrackLinkMarginTooSmall rootWidth requiredMargin)
  | otherwise = linkSequences root tracks rootWidth trackCount where
  rootWidth = maybe 0 Seq.length (Seq.lookup 0 root)
  trackCount = Seq.length tracks + 1
  requiredMargin = trackCount * labelWidth

linkSequences :: TrackRows -> Seq.Seq TrackRows -> Int -> Int -> Either LayoutError (Seq.Seq TrackRows)
linkSequences root tracks rootWidth trackCount = finishLinkedTracks <$> foldM (linkOne rootWidth trackCount) initialState (Seq.mapWithIndex indexedTrack tracks) where
  totalSubtrackHeight = sum (fmap trackWidth tracks)
  initialState = LinkState (extendRowsTo (totalSubtrackHeight + 1) rootWidth trackCount root) Seq.empty 0 totalSubtrackHeight

indexedTrack :: Int -> TrackRows -> (Int, TrackRows)
indexedTrack index track = (index + 1, track)

finishLinkedTracks :: LinkState -> Seq.Seq TrackRows
finishLinkedTracks linkState = one (linkRootRows linkState) <> linkedTracks linkState

trackWidth :: TrackRows -> Int
trackWidth = maybe 0 Seq.length . Seq.lookup 0

linkOne :: Int -> Int -> LinkState -> (Int, TrackRows) -> Either LayoutError LinkState
linkOne rootWidth trackCount linkState (trackIndex, trackRows) = updateLinkedTrack trackIndex (linkedTracks linkState) <$> avoidCollisions rootWidth trackCount trackIndex (linkRootRows linkState) trackRows (nextTrackOffset linkState) (trackWidth trackRows) (linkedTotalHeight linkState)

updateLinkedTrack :: Int -> Seq.Seq TrackRows -> CollisionResult -> LinkState
updateLinkedTrack trackIndex tracks result = LinkState (connectEntry trackIndex (collisionOffset result) (collisionHeight result) (connectExit (collisionOffset result) (collisionRootRows result))) (tracks |> collisionTrackRows result) (collisionOffset result + collisionHeight result) (collisionTotalHeight result)

avoidCollisions :: Int -> Int -> Int -> TrackRows -> TrackRows -> Int -> Int -> Int -> Either LayoutError CollisionResult
avoidCollisions = fix avoidCollisionsStep

avoidCollisionsStep :: (Int -> Int -> Int -> TrackRows -> TrackRows -> Int -> Int -> Int -> Either LayoutError CollisionResult) -> Int -> Int -> Int -> TrackRows -> TrackRows -> Int -> Int -> Int -> Either LayoutError CollisionResult
avoidCollisionsStep self rootWidth trackCount trackIndex rootRows trackRows offset height totalHeight
  | collision rootRows offset height trackIndex = self rootWidth trackCount trackIndex (extendRowsTo (totalHeight + 2) rootWidth trackCount rootRows) (fmap (one 18 <>) trackRows) (offset + 1) (height + 1) (totalHeight + 1)
  | otherwise = Right (CollisionResult rootRows trackRows offset height totalHeight)

collision :: TrackRows -> Int -> Int -> Int -> Bool
collision rows offset height trackIndex = any (occupiedAt rows) [(offset + height - 2, trackIndex * 3 - 1), (offset + height - 1, trackIndex * 3 - 1), (offset + height, trackIndex * 3 - 1), (offset + 1, 2), (offset + 2, 2), (offset + 3, 2)]

occupiedAt :: TrackRows -> (Int, Int) -> Bool
occupiedAt rows (rowIndex, columnIndex) = colourAt rows rowIndex columnIndex < 18

connectExit :: Int -> TrackRows -> TrackRows
connectExit offset rows = connectExitByCells (colourAt rows (offset + 1) 2) (colourAt rows (offset + 3) 2) offset rows

connectExitByCells :: Int -> Int -> Int -> TrackRows -> TrackRows
connectExitByCells firstCell thirdCell offset rows
  | firstCell /= 19 = setMany (setMany rows (offset + 1) [(1, 0), (2, 0), (3, 0)]) (offset + 2) [(0, 19), (1, 0), (2, 0), (3, 0)]
  | thirdCell /= 19 = setMany (setMany rows (offset + 2) [(0, 19), (1, 0), (2, 0), (3, 0)]) (offset + 3) [(1, 0), (2, 0), (3, 0)]
  | otherwise = setMany rows (offset + 2) [(0, 19), (1, 19), (2, 0)]

connectEntry :: Int -> Int -> Int -> TrackRows -> TrackRows
connectEntry trackIndex offset height rows = connectAfterEntry trackIndex offset height (connectBeforeEntry trackIndex offset height (foldl' (connectPriorPort (offset + height - 1)) rows [0 .. trackIndex - 1]))

connectPriorPort :: Int -> TrackRows -> Int -> TrackRows
connectPriorPort rowIndex rows priorIndex = setMany rows rowIndex [(priorIndex * 3, 19), (priorIndex * 3 + 1, 19), (priorIndex * 3 + 2, 0)]

connectBeforeEntry :: Int -> Int -> Int -> TrackRows -> TrackRows
connectBeforeEntry trackIndex offset height rows
  | colourAt rows (offset + height - 2) (trackIndex * 3 - 1) /= 19 = setMany rows (offset + height - 2) [(trackIndex * 3 - 2, 0), (trackIndex * 3 - 1, 0), (trackIndex * 3, 0)]
  | otherwise = rows

connectAfterEntry :: Int -> Int -> Int -> TrackRows -> TrackRows
connectAfterEntry trackIndex offset height rows
  | colourAt rows (offset + height) (trackIndex * 3 - 1) /= 19 = setMany rows (offset + height) [(trackIndex * 3 - 2, 0), (trackIndex * 3 - 1, 0), (trackIndex * 3, 0)]
  | otherwise = rows

colourAt :: TrackRows -> Int -> Int -> Int
colourAt rows rowIndex columnIndex = maybe 19 (valueAt columnIndex) (atMay rows rowIndex)

valueAt :: Int -> PietRow -> Int
valueAt index row = fromMaybe 19 (atMay row index)

setMany :: TrackRows -> Int -> [(Int, Int)] -> TrackRows
setMany rows rowIndex changes = maybe rows (replaceChangedRow rows rowIndex changes) (atMay rows rowIndex)

replaceChangedRow :: TrackRows -> Int -> [(Int, Int)] -> PietRow -> TrackRows
replaceChangedRow rows rowIndex changes row = replaceAt rowIndex (foldl' applyChange row changes) rows

applyChange :: PietRow -> (Int, Int) -> PietRow
applyChange row (column, colour) = replaceAt column colour row

extendRowsTo :: Int -> Int -> Int -> TrackRows -> TrackRows
extendRowsTo wantedLength rowWidth trackCount rows
  | rowCount >= wantedLength = rows
  | otherwise = rows <> Seq.replicate (wantedLength - rowCount) (linkBlankRow rowWidth trackCount) where
  rowCount = Seq.length rows

linkBlankRow :: Int -> Int -> PietRow
linkBlankRow rowWidth trackCount = Seq.fromList (take rowWidth (concat (replicate trackCount [18, 18, 19]) <> repeat 18))

atMay :: Seq.Seq a -> Int -> Maybe a
atMay values index
  | index < 0 = Nothing
  | otherwise = Seq.lookup index values

