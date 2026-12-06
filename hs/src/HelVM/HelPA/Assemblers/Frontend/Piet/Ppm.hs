module HelVM.HelPA.Assemblers.Frontend.Piet.Ppm (
  renderPpm,
  renderPpmP3,
  writePpmFile,
  assemblePpmFile,
) where

import           HelVM.HelPA.Assemblers.Frontend.Piet.Layout

import qualified Data.ByteString                             as ByteString
import           Data.ByteString.Builder                     (Builder, char8, intDec, string8, toLazyByteString)
import qualified Data.Sequence                               as Seq

type Strip = (Int, Int, [[Int]])
type PpmImage = (Int, Int, [[Int]])

assemblePpmFile :: FilePath -> [[LayoutItem]] -> IO (Either LayoutError ())
assemblePpmFile path = either (pure . Left) (fmap Right . writePpmFile path) . layoutAndLinkTracks

writePpmFile :: FilePath -> Seq.Seq TrackRows -> IO ()
writePpmFile path = writeFileBS path . renderPpm

renderPpm :: Seq.Seq TrackRows -> ByteString.ByteString
renderPpm = renderPpmP6 . imagePixels

renderPpmP3 :: Seq.Seq TrackRows -> ByteString.ByteString
renderPpmP3 = renderPpmAscii . imagePixels

imagePixels :: Seq.Seq TrackRows -> PpmImage
imagePixels tracks
  | all Seq.null tracks = (1, 1, [[18]])
  | otherwise = renderStrips (map makeStrip (toList tracks))

renderStrips :: [Strip] -> PpmImage
renderStrips ((rootWidth, rootHeight, rootRows) : otherStrips) =
  (imageWidth, imageHeight, rootPixels <> lowerPixels) where
    lowerHeight = sum (map stripWidth otherStrips)
    lowerWidth = sum (map stripHeight otherStrips)
    imageWidth = max rootWidth lowerWidth
    imageHeight = rootHeight + lowerHeight
    rootPixels = map (rootImageRow imageWidth rootRows) [0 .. rootHeight - 1]
    lowerPixels = map (lowerImageRow imageWidth otherStrips) [0 .. lowerHeight - 1]
renderStrips [] = (1, 1, [[18]])

renderPpmP6 :: PpmImage -> ByteString.ByteString
renderPpmP6 (width, height, rows) = ppmHeader width height <> ByteString.pack (concatMap rgb (concat rows))

renderPpmAscii :: PpmImage -> ByteString.ByteString
renderPpmAscii (width, height, rows) = toStrict (toLazyByteString (ppmAsciiHeader width height <> foldMap renderPpmAsciiRow rows))

ppmAsciiHeader :: Int -> Int -> Builder
ppmAsciiHeader width height = string8 "P3\n" <> intDec width <> char8 ' ' <> intDec height <> string8 "\n255\n"

renderPpmAsciiRow :: [Int] -> Builder
renderPpmAsciiRow = (<> char8 '\n') . mconcat . intersperse (char8 ' ') . concatMap (map (intDec . fromIntegral) . rgb)

makeStrip :: TrackRows -> Strip
makeStrip rows = maybe (0, 0, []) (makeStripWithFirstRow rows) (Seq.lookup 0 rows)

makeStripWithFirstRow :: TrackRows -> PietRow -> Strip
makeStripWithFirstRow rows firstRow = (Seq.length rows, Seq.length firstRow, stripPixels rows (Seq.length rows))

stripPixels :: TrackRows -> Int -> [[Int]]
stripPixels rows passCount = map (stripPixelRow rowsWithWidths) [1 .. passCount] where
  rowsWithWidths = map rowWithWidth (toList rows)

rowWithWidth :: PietRow -> (Int, PietRow)
rowWithWidth row = (Seq.length row, row)

stripPixelRow :: [(Int, PietRow)] -> Int -> [Int]
stripPixelRow rows passIndex = map (stripPixel passIndex) rows

stripPixel :: Int -> (Int, PietRow) -> Int
stripPixel passIndex (rowWidth, row) = fromMaybe 18 (Seq.lookup (rowWidth - passIndex) row)

rootImageRow :: Int -> [[Int]] -> Int -> [Int]
rootImageRow imageWidth rows rowIndex = take imageWidth (fromMaybe [] (atMay rows rowIndex) <> repeat 18)

lowerImageRow :: Int -> [Strip] -> Int -> [Int]
lowerImageRow imageWidth strips imageRow = padRow imageWidth (concatMap (stripImageRow imageRow) strips)

stripImageRow :: Int -> Strip -> [Int]
stripImageRow imageRow (width, height, rows)
  | imageRow >= width = replicate height 18
  | otherwise = map (stripImagePixel imageRow height rows) [0 .. height - 1]

stripImagePixel :: Int -> Int -> [[Int]] -> Int -> Int
stripImagePixel imageRow pixelHeight rows columnIndex = maybe 18 (`cellAt` imageRow) (atMay rows (pixelHeight - columnIndex - 1))

stripWidth :: Strip -> Int
stripWidth (width, _, _) = width

stripHeight :: Strip -> Int
stripHeight (_, height, _) = height

padRow :: Int -> [Int] -> [Int]
padRow width row = take width (row <> repeat 18)

cellAt :: [Int] -> Int -> Int
cellAt row index = fromMaybe 18 (atMay row index)

atMay :: [a] -> Int -> Maybe a
atMay values index
  | index < 0 = Nothing
  | otherwise = listToMaybe (drop index values)

ppmHeader :: Int -> Int -> ByteString.ByteString
ppmHeader width height = toStrict (toLazyByteString (string8 "P6\n\n" <> intDec width <> char8 ' ' <> intDec height <> string8 "\n255\n"))

rgb :: Int -> [Word8]
rgb 0  = [0xff, 0xc0, 0xc0]
rgb 1  = [0xff, 0xff, 0xc0]
rgb 2  = [0xc0, 0xff, 0xc0]
rgb 3  = [0xc0, 0xff, 0xff]
rgb 4  = [0xc0, 0xc0, 0xff]
rgb 5  = [0xff, 0xc0, 0xff]
rgb 6  = [0xff, 0x00, 0x00]
rgb 7  = [0xff, 0xff, 0x00]
rgb 8  = [0x00, 0xff, 0x00]
rgb 9  = [0x00, 0xff, 0xff]
rgb 10 = [0x00, 0x00, 0xff]
rgb 11 = [0xff, 0x00, 0xff]
rgb 12 = [0xc0, 0x00, 0x00]
rgb 13 = [0xc0, 0xc0, 0x00]
rgb 14 = [0x00, 0xc0, 0x00]
rgb 15 = [0x00, 0xc0, 0xc0]
rgb 16 = [0x00, 0x00, 0xc0]
rgb 17 = [0xc0, 0x00, 0xc0]
rgb 18 = [0x00, 0x00, 0x00]
rgb 19 = [0xff, 0xff, 0xff]
rgb _  = [0x00, 0x00, 0x00]

