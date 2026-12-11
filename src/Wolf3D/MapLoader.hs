{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE RecordWildCards #-}

module Wolf3D.MapLoader where

import Data.Binary.Get qualified as B
import Data.Bits (Bits (shiftL), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word16, Word32, Word8)

---------------------------------------------------------------------

_MAPHEAD_FILE :: FilePath
_MAPHEAD_FILE = "data/MAPHEAD.WL6"

_MAP_FILE :: FilePath
_MAP_FILE = "data/GAMEMAPS.WL6"

_TEXTURE_FILE :: FilePath
_TEXTURE_FILE = "data/VSWAP.WL6"

_PLANE_SIZE :: Int
_PLANE_SIZE = 3

_OFFSET_SIZE :: Int
_OFFSET_SIZE = 100

_TEXTURE_SIZE :: Int
_TEXTURE_SIZE = 64

_MAP_NAME_BYTE_SIZE :: Int
_MAP_NAME_BYTE_SIZE = 16

_NEAR_TAG :: Word8
_NEAR_TAG = 0xA7

_FAR_TAG :: Word8
_FAR_TAG = 0xA8

---------------------------------------------------------------------

type MapHeadPath = FilePath

type MapPath = FilePath

type RlewTag = Word16

type HeaderOffset = Word32

type MapChunk = BS.ByteString

data MapHead = MapHead
  { rlewTag :: RlewTag,
    headerOffsets :: VU.Vector HeaderOffset -- Length 100
  }
  deriving stock (Show)

data MapMeta = MapMeta
  { planeStart :: VU.Vector HeaderOffset, -- 3,
    planeLength :: VU.Vector Word16, -- 3
    width :: Word16,
    height :: Word16,
    name :: ByteString -- 16 bytes
  }
  deriving stock (Show)

data TextureMeta = TextureMeta
  { totalChunks :: Word16,
    spriteStart :: Word16,
    soundStart :: Word16,
    chunkOffsets :: VU.Vector Word32, -- N totalChunks
    chunkLengths :: VU.Vector Word16 -- N totalChunks
  }
  deriving stock (Show)

type Wall = ByteString

data Assets = Assets
  { walls :: V.Vector Wall,
    sprites :: V.Vector Sprite,
    sounds :: V.Vector ByteString
  }
  deriving stock (Show)

data DecodedMap = DecodedMap
  { plane0 :: VU.Vector Word16,
    plane1 :: VU.Vector Word16,
    plane2 :: VU.Vector Word16,
    width :: Word16,
    height :: Word16,
    name :: Text
  }
  deriving stock (Show)

data Post = Post
  { startY :: Int,
    pixels :: ByteString
  }
  deriving stock (Show)

type SpriteColumn = V.Vector Post

type Sprite = V.Vector SpriteColumn

newtype CompressedMapChunks = CompressedMapChunks (MapChunk, MapChunk, MapChunk) deriving stock (Show)

type CarmackExpandedMapPlanes = (VU.Vector Word16, VU.Vector Word16, VU.Vector Word16)

---------------------------------------------------------------------

readMapHead :: BS.ByteString -> MapHead
readMapHead = B.runGet getMapHead
  where
    getMapHead :: B.Get MapHead
    getMapHead = MapHead <$> B.getWord16le <*> getOffsets

    getOffsets :: B.Get (VU.Vector Word32)
    getOffsets = VU.replicateM _OFFSET_SIZE B.getWord32le

seekMap :: BS.ByteString -> HeaderOffset -> MapMeta
seekMap _ offset | offset == 0 = error "Void offset"
seekMap mapFileContent offset =
  let headerStart = BS.drop (fromIntegral offset) mapFileContent
   in B.runGet getMap headerStart
  where
    getMap :: B.Get MapMeta
    getMap =
      MapMeta
        <$> VU.replicateM _PLANE_SIZE B.getWord32le -- planeStart
        <*> VU.replicateM _PLANE_SIZE B.getWord16le -- planeLength
        <*> B.getWord16le -- width
        <*> B.getWord16le -- height
        <*> B.getByteString _MAP_NAME_BYTE_SIZE -- name

getMapChunks :: BS.ByteString -> MapMeta -> CompressedMapChunks
getMapChunks mapFileContent MapMeta {planeStart = ps, planeLength = pl} =
  let planes = VU.toList $ VU.zip ps pl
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

    readTokens :: VU.Vector Word16 -> Int -> B.Get (VU.Vector Word16)
    readTokens buffer bufferSize
      | VU.length buffer >= bufferSize = pure buffer
      | otherwise = do
          words' <- readToken buffer
          let newBuffer = buffer <> words' in readTokens newBuffer bufferSize
      where
        processPointer :: Word8 -> Word8 -> VU.Vector Word16 -> B.Get (VU.Vector Word16)
        processPointer lo hi buffer'
          | lo == _ESCAPED = do
              b <- B.getWord8
              pure $ VU.singleton (weld b hi)
          | hi == _NEAR_TAG = do
              backOffset <- B.getWord8
              let wordsToRepeat = VU.drop (VU.length buffer' - fromIntegral backOffset) buffer'
              pure $ cycleN (fromIntegral lo) wordsToRepeat
          | hi == _FAR_TAG = do
              startOffset <- B.getWord16le
              let wordsToRepeat = VU.drop (fromIntegral startOffset) buffer'
              pure $ cycleN (fromIntegral lo) wordsToRepeat
          | otherwise =
              error "not a pointer token"

        cycleN :: Int -> VU.Vector Word16 -> VU.Vector Word16
        cycleN n v
          | VU.null v = VU.empty
          | otherwise = VU.generate n (\i -> v VU.! (i `mod` VU.length v))

        readToken :: VU.Vector Word16 -> B.Get (VU.Vector Word16)
        readToken buffer' = do
          lo <- B.getWord8
          hi <- B.getWord8

          case hi of
            b | b == _FAR_TAG || b == _NEAR_TAG -> processPointer lo b buffer'
            _ -> pure $ VU.singleton (weld lo hi)

    expand :: BS.ByteString -> VU.Vector Word16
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
        (expandSize, payload) = fromMaybe (error "Invalid map plane") (VU.uncons mapPlane)
        bufferSize :: Int = fromIntegral expandSize `div` 2

        expandPlane :: VU.Vector Word16 -> [Word16] -> VU.Vector Word16
        expandPlane payload' buffer | VU.null payload' = VU.fromList $ reverse buffer
        expandPlane _ buffer | length buffer >= bufferSize = VU.fromList $ reverse buffer
        expandPlane payload' buffer = case VU.uncons payload' of
          Just (x, xs)
            | x /= rlewTag' -> expandPlane xs (x : buffer)
            | otherwise -> case VU.splitAt 2 xs of
                ([count, word], xs') -> expandPlane xs' $ replicate (fromIntegral count) word <> buffer
                _ -> error "Invalid map plane"
          Nothing -> error "Invalid map plane"

decodeMap :: Int -> IO DecodedMap
decodeMap l = do
  mapHeaderContent <- BS.readFile _MAPHEAD_FILE
  mapContent <- BS.readFile _MAP_FILE
  let mh = readMapHead mapHeaderContent
      meta = seekMap mapContent (headerOffsets mh VU.! l)
      cs = getMapChunks mapContent meta
      cPlanes = carmackExpand cs
  pure $ rlewExpand (rlewTag mh) meta cPlanes

expandTextureMeta :: BS.ByteString -> TextureMeta
expandTextureMeta = B.runGet getTextures
  where
    getTextures :: B.Get TextureMeta
    getTextures = do
      totalChunks <- B.getWord16le
      spriteStart <- B.getWord16le
      soundStart <- B.getWord16le

      let totalChunkInt = fromIntegral totalChunks

      chunkOffsets <- VU.replicateM totalChunkInt B.getWord32le
      chunkLengths <- VU.replicateM totalChunkInt B.getWord16le

      pure TextureMeta {..}

decodeAssets :: IO Assets
decodeAssets = do
  content <- B.readFile _TEXTURE_FILE

  let meta = expandTextureMeta $ BS.fromStrict content
      spriteI = fromIntegral $ spriteStart meta
      soundI = fromIntegral $ soundStart meta
      totalI = fromIntegral $ totalChunks meta

      walls = getChunks content meta 0 spriteI
      sprites = V.map decodeChunk $ getChunks content meta spriteI soundI
      sounds = getChunks content meta soundI totalI

  pure Assets {..}
  where
    decodeChunk :: ByteString -> Sprite
    decodeChunk chunk = B.runGet decodesprite (BS.fromStrict chunk)
      where
        decodePosts :: B.Get [Post]
        decodePosts = do
          endY <- (`div` 2) . fromIntegral <$> B.getWord16le

          case endY of
            0 -> pure mempty
            _ -> do
              pixelOffset <- fromIntegral <$> B.getInt16le -- signed
              startY <- (`div` 2) . fromIntegral <$> B.getWord16le

              let offset = pixelOffset + startY
                  len = endY - startY
                  pixels = B.take len $ B.drop offset chunk

              posts <- decodePosts

              pure (Post {..} : posts)

        decodespriteColumn :: Word16 -> SpriteColumn
        decodespriteColumn offset =
          let content = BS.fromStrict $ B.drop (fromIntegral offset) chunk
           in V.fromList $ B.runGet decodePosts content

        decodesprite :: B.Get (V.Vector SpriteColumn)
        decodesprite = do
          firstCol <- B.getWord16le
          lastCol <- B.getWord16le
          offsets <- V.replicateM (fromIntegral $ lastCol - firstCol + 1) B.getWord16le

          pure $
            V.replicate (fromIntegral firstCol) mempty
              <> V.map decodespriteColumn offsets
              <> V.replicate (_TEXTURE_SIZE - 1 - fromIntegral lastCol) mempty

    getChunks :: ByteString -> TextureMeta -> Int -> Int -> V.Vector ByteString
    getChunks content meta start end = V.generate (end - start) $ getChunk . (+ start)
      where
        getChunk :: Int -> ByteString
        getChunk i =
          let offset = fromIntegral $ chunkOffsets meta VU.! i
              len = fromIntegral $ chunkLengths meta VU.! i
           in if offset == 0
                then B.empty
                else B.take len $ B.drop offset content

-- pure $ rlewExpand (rlewTag mh) meta cPlanes
