{-# LANGUAGE DuplicateRecordFields #-}

module Wolf3D.MapLoader where

import Control.Monad (replicateM)
import Data.Binary.Get qualified as B
import Data.Bits (Bits (shiftL), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BS
import Data.List (uncons)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)
import Data.Word (Word16, Word32, Word8)

---------------------------------------------------------------------

_MAPHEAD_FILE :: FilePath
_MAPHEAD_FILE = "data/MAPHEAD.WL6"

_MAP_FILE :: FilePath
_MAP_FILE = "data/GAMEMAPS.WL6"

_PLANE_SIZE :: Int
_PLANE_SIZE = 3

_OFFSET_SIZE :: Int
_OFFSET_SIZE = 100

_MAP_NAME_BYTE_SIZE :: Int
_MAP_NAME_BYTE_SIZE = 16

_NEAR_TAG :: Word8
_NEAR_TAG = 0xA7

_FAR_TAG :: Word8
_FAR_TAG = 0xA8

------------------

type MapHeadPath = FilePath

type MapPath = FilePath

type RlewTag = Word16

type HeaderOffset = Word32

type MapChunk = BS.ByteString

data MapHead = MapHead
  { rlewTag :: RlewTag,
    headerOffsets :: [HeaderOffset] -- Length 100
  }
  deriving stock (Show)

data MapMeta = MapMeta
  { planeStart :: [HeaderOffset], -- 3,
    planeLength :: [Word16], -- 3
    width :: Word16,
    height :: Word16,
    name :: ByteString -- 16 bytes
  }
  deriving stock (Show)

data DecodedMap = DecodedMap
  { plane0 :: [Word16],
    plane1 :: [Word16],
    plane2 :: [Word16],
    width :: Word16,
    height :: Word16,
    name :: Text
  }
  deriving stock (Show)

newtype CompressedMapChunks = CompressedMapChunks (MapChunk, MapChunk, MapChunk) deriving stock (Show)

type CarmackExpandedMapPlanes = ([Word16], [Word16], [Word16])

------------------

readMapHead :: BS.ByteString -> MapHead
readMapHead = B.runGet getMapHead
  where
    getMapHead :: B.Get MapHead
    getMapHead = MapHead <$> B.getWord16le <*> getOffsets

    getOffsets :: B.Get [Word32]
    getOffsets = replicateM _OFFSET_SIZE B.getWord32le

seekMap :: BS.ByteString -> HeaderOffset -> MapMeta
seekMap _ offset | offset == 0 = error "Void offset"
seekMap mapFileContent offset =
  let headerStart = BS.drop (fromIntegral offset) mapFileContent
   in B.runGet getMap headerStart
  where
    getMap :: B.Get MapMeta
    getMap =
      MapMeta
        <$> replicateM _PLANE_SIZE B.getWord32le -- planeStart
        <*> replicateM _PLANE_SIZE B.getWord16le -- planeLength
        <*> B.getWord16le -- width
        <*> B.getWord16le -- height
        <*> B.getByteString _MAP_NAME_BYTE_SIZE -- name

getMapChunks :: BS.ByteString -> MapMeta -> CompressedMapChunks
getMapChunks mapFileContent MapMeta {planeStart = ps, planeLength = pl} =
  let planes = zip ps pl
      chunkContent = chunk mapFileContent
      chunks = map chunkContent planes
   in case chunks of
        [c0, c1, c2] -> CompressedMapChunks (c0, c1, c2)
        _ -> error "Failed slicing map chunks"
  where
    chunk :: BS.ByteString -> (HeaderOffset, Word16) -> BS.ByteString
    chunk content' (ps', pl') =
      let offset = BS.drop (fromIntegral ps') content'
          planeLength = fromIntegral pl'
       in B.runGet (B.getLazyByteString planeLength) offset

-- TODO: use vectors
carmackExpand :: CompressedMapChunks -> CarmackExpandedMapPlanes
carmackExpand (CompressedMapChunks (c0, c1, c2)) = (expand c0, expand c1, expand c2)
  where
    _ESCAPED :: Word8 = 0

    weld :: Word8 -> Word8 -> Word16
    weld x y = fromIntegral x .|. (fromIntegral y `shiftL` 8)

    readTokens :: [Word16] -> Int -> B.Get [Word16]
    readTokens buffer bufferSize
      | length buffer >= bufferSize = pure buffer
      | otherwise = do
          words' <- readToken buffer
          let newBuffer = buffer <> words' in readTokens newBuffer bufferSize
      where
        processPointer :: Word8 -> Word8 -> [Word16] -> B.Get [Word16]
        processPointer lo hi buffer'
          | lo == _ESCAPED = do
              b <- B.getWord8
              pure [weld b hi]
          | hi == _NEAR_TAG = do
              backOffset <- B.getWord8
              let wordsToRepeat = drop (length buffer' - fromIntegral backOffset) buffer'
              pure $ take (fromIntegral lo) $ cycle wordsToRepeat
          | hi == _FAR_TAG = do
              startOffset <- B.getWord16le
              let wordsToRepeat = drop (fromIntegral startOffset) buffer'
              pure $ take (fromIntegral lo) $ cycle wordsToRepeat
          | otherwise =
              error "not a pointer token"

        readToken :: [Word16] -> B.Get [Word16]
        readToken buffer' = do
          lo <- B.getWord8
          hi <- B.getWord8

          case hi of
            b | b == _FAR_TAG || b == _NEAR_TAG -> processPointer lo b buffer'
            _ -> pure [weld lo hi]

    expand :: BS.ByteString -> [Word16]
    expand chunk = do
      let (expandSizeBs, payload) = BS.splitAt 2 chunk
          expandSize = B.runGet B.getWord16le expandSizeBs
          bufferSize :: Int = fromIntegral expandSize `div` 2
       in B.runGet (readTokens mempty bufferSize) payload

rlewExpand :: RlewTag -> MapMeta -> CarmackExpandedMapPlanes -> DecodedMap
rlewExpand rlewTag' (MapMeta {width = w, height = h, name = n}) (m0, m1, m2) =
  DecodedMap (expand m0) (expand m1) (expand m2) w h (decodeUtf8 n)
  where
    expand mapPlane = expandPlane payload mempty
      where
        (expandSize, payload) = fromMaybe (error "Invalid map plane") (uncons mapPlane)
        bufferSize :: Int = fromIntegral expandSize `div` 2

        expandPlane :: [Word16] -> [Word16] -> [Word16]
        expandPlane [] buffer = reverse buffer -- reverse since we appended to list
        expandPlane _ buffer | length buffer >= bufferSize = reverse buffer
        expandPlane (x : xs) buffer
          | x /= rlewTag' = expandPlane xs (x : buffer)
          | otherwise = case splitAt 2 xs of
              ([count, word], xs') -> expandPlane xs' $ replicate (fromIntegral count) word <> buffer
              _ -> error "Invalid map plane"

decodeMap :: Int -> IO DecodedMap
decodeMap l = do
  mapHeaderContent <- BS.readFile _MAPHEAD_FILE
  mapContent <- BS.readFile _MAP_FILE
  let mh = readMapHead mapHeaderContent
      meta = seekMap mapContent (headerOffsets mh !! l)
      cs = getMapChunks mapContent meta
      cPlanes = carmackExpand cs
  pure $ rlewExpand (rlewTag mh) meta cPlanes
