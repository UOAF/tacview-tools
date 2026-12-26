module Data.Tacview.Zip where

import Codec.Compression.Zlib.Internal
import Control.Applicative
import Control.Exception (throwIO)
import Control.Monad
import Control.Monad.Trans.State.Strict
import Data.Binary.Get
import Data.Binary.Put
import Data.Bits
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Digest.CRC32 (crc32Update)
import Data.Word
import GHC.IO.Exception
import Pipes
import Pipes.Binary (DecodingError(..))
import Pipes.Binary qualified as PBin
import Pipes.ByteString qualified as PByte
import System.IO

-- We just need to consume the entry and that we'll be Deflating
data CompressionMethod = Stored | Deflated

data FileEntry = FileEntry {
    method :: !CompressionMethod,
    crc :: !(Maybe Word32),
    -- Nothing if the ZIP was streamed: the writer didn't know the lengths until after the data.
    compressedLength :: Maybe Word64,
    uncompressedLength :: Maybe Word64
}

fileEntry :: Get FileEntry
fileEntry = do
    -- local file header signature     4 bytes  (0x04034b50)
    magic <- getWord32le -- 'PK34'
    unless (magic == 0x04034b50) $ fail "Not a ZIP archive/no entries"
    -- version needed to extract       2 bytes
    skip 2
    -- general purpose bit flag        2 bytes
    flags <- getWord16le
    -- Bit 3: the archive was streamed, so sizes here are zero, and the real ones follow the data
    -- in a "data descriptor".
    -- Some writers set the bit but provide the sizes anyway. Use those.
    let streamed = testBit flags 3
        known :: (Eq n, Num n) => n -> Maybe n
        known n = if streamed && n == 0 then Nothing else Just n
    -- compression method              2 bytes
    method <- getWord16le >>= \case
        0 -> pure Stored
        8 -> pure Deflated
        _ -> fail "ZIP entry isn't Stored or Deflated"
    -- last mod file time              2 bytes
    -- last mod file date              2 bytes
    skip 4
    -- crc-32                          4 bytes
    ecrc <- known <$> getWord32le
    -- compressed size                 4 bytes
    csize <- getWord32le
    -- uncompressed size               4 bytes
    usize <- getWord32le
    -- file name length                2 bytes
    -- extra field length              2 bytes
    filenameLength <- getWord16le
    extraFieldLength <- getWord16le
    -- file name (variable size)
    skip $ fromIntegral filenameLength
    -- extra field (variable size)
    mZ64 <- extraFields (fromIntegral extraFieldLength) Nothing
    case mZ64 of
        Nothing -> pure $
            FileEntry method ecrc (known $ fromIntegral csize) (known $ fromIntegral usize)
        Just z64 -> do
            -- Some writers include the Zip64 field even when the 32-bit sizes are valid.
            -- The standard forbids this, but life is chaos.
            let pick size32 size64 = if size32 == 0xFFFFFFFF then size64 else fromIntegral size32
            pure $ FileEntry method ecrc
                (known . pick csize $ zip64CompressedSize z64)
                (known . pick usize $ zip64OriginalSize z64)


{-
   4.5.3 -Zip64 Extended Information Extra Field (0x0001):

      The following is the layout of the zip64 extended
      information "extra" block. If one of the size or
      offset fields in the Local or Central directory
      record is too small to hold the required data,
      a Zip64 extended information record is created.
      The order of the fields in the zip64 extended
      information record is fixed, but the fields MUST
      only appear if the corresponding Local or Central
      directory record field is set to 0xFFFF or 0xFFFFFFFF.

      Note: all fields stored in Intel low-byte/high-byte order.

        Value      Size       Description
        -----      ----       -----------
(ZIP64) 0x0001     2 bytes    Tag for this "extra" block type
        Size       2 bytes    Size of this "extra" block
        Original
        Size       8 bytes    Original uncompressed file size
        Compressed
        Size       8 bytes    Size of compressed data
        Relative Header
        Offset     8 bytes    Offset of local header record
        Disk Start
        Number     4 bytes    Number of the disk on which
                              this file starts

      This entry in the Local header MUST include BOTH original
      and compressed file size fields. If encrypting the
      central directory and bit 13 of the general purpose bit
      flag is set indicating masking, the value stored in the
      Local Header for the original file size will be zero.
-}
data Zip64Lengths = Zip64Lengths {
    zip64OriginalSize :: !Word64,
    zip64CompressedSize :: !Word64
}

extraField :: Get (Int, Maybe Zip64Lengths)
extraField = do
    btype <- getWord16le
    bsize <- fromIntegral <$> getWord16le :: Get Int
    if btype == 0x0001
        then do
            when (bsize /= 16) $ fail "Expected 16-byte Zip64 Extended Information Extra Field"
            zos <- getWord64le
            zcs <- getWord64le
            pure (20, Just $ Zip64Lengths zos zcs)
        else do
            skip bsize
            pure (4 + bsize, Nothing)

extraFields :: Int -> Maybe Zip64Lengths -> Get (Maybe Zip64Lengths)
extraFields 0 mZ64 = pure mZ64
extraFields efSize mZ64 = do
    (nextSize, mNext) <- extraField
    when (nextSize > efSize) $ fail "extra fields overran end of local file entry"
    case (mZ64, mNext) of
        (Just _, Just _) -> fail "found more than one Zip64 Extended Information Extra Fields"
        _ -> extraFields (efSize - nextSize) (mZ64 <|> mNext)

-- | Whether we got all of an entry, the file ended first, or the data doesn't match its CRC-32.
data Ending = Complete | Truncated | Corrupt deriving stock (Eq, Show)

-- | Passes bytes through, and returns their CRC-32.
withCrc :: Producer ByteString IO r -> Producer ByteString IO (Word32, r)
withCrc = go 0 where
    go !c p = lift (next p) >>= \case
        Left r -> pure (c, r)
        Right (buf, pNext) -> yield buf >> go (crc32Update c buf) pNext

-- | The CRC-32 that follows a streamed entry.
--
-- @
--   4.3.9  Data descriptor:
--
--        crc-32                          4 bytes
--        compressed size                 4 bytes
--        uncompressed size               4 bytes
--
--      4.3.9.1 This descriptor MUST exist if bit 3 of the general
--      purpose bit flag is set (see below).  It is byte aligned
--      and immediately follows the last byte of compressed data.
--      This descriptor SHOULD be used only when it was not possible to
--      seek in the output .ZIP file, e.g., when the output .ZIP file
--      was standard output or a non-seekable device.  For ZIP64(tm) format
--      archives, the compressed and uncompressed sizes are 8 bytes each.
--
--      4.3.9.2 When compressing files, compressed and uncompressed sizes
--      SHOULD be stored in ZIP64 format (as 8 byte values) when a
--      file's size exceeds 0xFFFFFFFF.   However ZIP64 format MAY be
--      used regardless of the size of a file.  When extracting, if
--      the zip64 extended information extra field is present for
--      the file the compressed and uncompressed sizes will be 8
--      byte values.
--
--      4.3.9.3 Although not originally assigned a signature, the value
--      0x08074b50 has commonly been adopted as a signature value
--      for the data descriptor record.  Implementers SHOULD be
--      aware that ZIP files MAY be encountered with or without this
--      signature marking data descriptors and SHOULD account for
--      either case when reading ZIP files to ensure compatibility
-- @
descriptorCrc :: Get Word32
descriptorCrc = getWord32le >>= \case
    -- 'PK78'
    0x08074b50 -> getWord32le
    c -> pure c

-- | Checks an entry's data against its CRC-32, from the header or else from the data descriptor.
checked :: Maybe Word32 -> Producer ByteString IO (Ending, Producer ByteString IO r) -> Producer ByteString IO Ending
checked mcrc p = withCrc p >>= \case
    (actual, (Complete, rest)) -> do
        expected <- case mcrc of
            Just c -> pure $ Right c
            Nothing -> lift $ evalStateT (PBin.decodeGet descriptorCrc) rest
        pure $ case expected of
            Right c | c /= actual -> Corrupt
            -- If the file ends before the data descriptor, we still have all the data.
            _ -> Complete
    (_, (ending, _)) -> pure ending

-- | Yields the given number of bytes.
stored :: Word64 -> Producer ByteString IO r -> Producer ByteString IO (Ending, Producer ByteString IO r)
stored 0 p = pure (Complete, p)
stored n p = lift (next p) >>= \case
    Left r -> pure (Truncated, pure r)
    Right (buf, pNext)
        | len <= n -> yield buf >> stored (n - len) pNext
        | otherwise -> do
            let (ours, after) = BS.splitAt (fromIntegral n) buf
            yield ours
            pure (Complete, yield after >> pNext)
        where len = fromIntegral $ BS.length buf

inflate :: Producer ByteString IO r -> Producer ByteString IO (Ending, Producer ByteString IO r)
inflate = go (decompressIO rawFormat defaultDecompressParams)
    where go zdec p = case zdec of
            DecompressInputRequired feed -> do
                lift (next p) >>= \case
                    Left rest -> do
                        -- EOF!?
                        -- Unless the file is truncated, we shouldn't get here just reading the first entry
                        -- (there's the central directory and all sorts of fun to follow!)
                        -- Feed the zlib decoder "done" to get whatever output it has left:
                        s <- lift $ feed BS.empty
                        go s (pure rest)
                    Right (buf, pNext)
                        -- As a matter of course, Pipes.ByteString.fromHandle
                        -- isn't going to give us empty buffers until we hit EOF,
                        -- but `pipes` treats this as a normal occurrence. Keep movin'.
                        | BS.null buf -> go zdec pNext
                        | otherwise -> do
                            s <- lift $ feed buf
                            go s pNext
            DecompressOutputAvailable out getNext -> do
                yield out
                s <- lift getNext
                go s p
            DecompressStreamEnd rest -> pure (Complete, yield rest >> p)
            DecompressStreamError TruncatedInput -> pure (Truncated, p)
            DecompressStreamError err -> lift $ throwIO err

withFirstFileEntry :: FilePath -> (Producer ByteString IO Ending -> Maybe Word64 -> IO a) -> IO a
withFirstFileEntry z act = withBinaryFile z ReadMode $ \h -> do
    let hp = PByte.fromHandle h :: Producer ByteString IO ()
    (entryOrErr, rest) <- runStateT (PBin.decodeGet fileEntry) hp
    let bail :: String -> IO b
        bail = zipError z h
    entry <- either (bail . deMessage) pure entryOrErr
    -- Guard against a writer who doesn't set bit 3 (indicating streaming),
    -- but died before seeking back to the local file entry to update lengths.
    let ulen = mfilter (/= 0) entry.uncompressedLength
    case entry.method of
        Stored -> case entry.compressedLength of
            Just clen -> act (checked entry.crc $ stored clen rest) ulen
            -- Deflate marks its own end, but nothing marks the end of stored data.
            Nothing -> bail "Can't read a streamed ZIP entry that is Stored without a length"
        Deflated -> act (checked entry.crc $ inflate rest) ulen

zipError :: FilePath -> Handle -> String -> IO a
zipError fp h e = ioError $ IOError (Just h) ProtocolError "" e Nothing (Just fp)

-- | Passes bytes through, and returns their count.
withLength :: Producer ByteString IO r -> Producer ByteString IO (Word64, r)
withLength = go 0 where
    go !n p = lift (next p) >>= \case
        Left r -> pure (n, r)
        Right (buf, pNext) -> yield buf >> go (n + fromIntegral (BS.length buf)) pNext

deflate :: Producer ByteString IO r -> Producer ByteString IO r
deflate = go (compressIO rawFormat params)
    where
        -- Level 7 takes about 15% more time than the default (6).
        -- Levels 8 and 9 take twice the time, with diminishing returns.
        params = defaultCompressParams { compressLevel = compressionLevel 7 }
        go zenc p = case zenc of
            CompressInputRequired feed -> lift (next p) >>= \case
                Left r -> do
                    s <- lift $ feed BS.empty
                    go s (pure r)
                Right (buf, pNext)
                    -- Same as above -
                    -- as a matter of course, we won't provide empty buffers,
                    -- but `pipes` treats this as a normal occurrence. Keep movin'.
                    | BS.null buf -> go zenc pNext
                    | otherwise -> do
                        s <- lift $ feed buf
                        go s pNext
            CompressOutputAvailable out getNext -> do
                yield out
                s <- lift getNext
                go s p
            CompressStreamEnd -> p

entryName :: ByteString
entryName = "acmi.txt"

archiveComment :: ByteString
archiveComment = "Generated with tacview-filter"

-- | The value of a 32-bit field when the real value is in a Zip64 record.
--
-- @
--      4.4.1.4  If one of the fields in the end of central directory
--      record is too small to hold required data, the field SHOULD be
--      set to -1 (0xFFFF or 0xFFFFFFFF) and the ZIP64 format record
--      SHOULD be created.
-- @
inZip64 :: Word64
inZip64 = 0xFFFFFFFF

-- | Fields that the local header and the central directory share.
putCommon :: Word32 -> Put
putCommon ecrc = do
    -- version needed to extract       2 bytes
    putWord16le 45 -- 4.5 - File uses ZIP64 format extensions
    -- general purpose bit flag        2 bytes
    putWord16le 0
    -- compression method              2 bytes
    putWord16le 8 -- Deflated
    -- last mod file time              2 bytes
    -- last mod file date              2 bytes
    -- 1980-01-01 00:00:00, the first valid ZIP date.
    putWord16le 0x0000
    putWord16le 0x0021
    -- crc-32                          4 bytes
    putWord32le ecrc

-- | A local file header, given the entry's CRC-32, uncompressed size, and compressed size.
--
-- We write this before we know the sizes, then write it again once we do.
-- Always use the Zip64 field, so that the length stays the same.
localHeader :: Word32 -> Word64 -> Word64 -> Put
localHeader ecrc usize csize = do
    -- local file header signature     4 bytes  (0x04034b50)
    putWord32le 0x04034b50 -- 'PK34'
    -- version needed to extract, through crc-32
    putCommon ecrc
    -- compressed size                 4 bytes
    putWord32le $ fromIntegral inZip64
    -- uncompressed size               4 bytes
    putWord32le $ fromIntegral inZip64
    -- file name length                2 bytes
    putWord16le . fromIntegral $ BS.length entryName
    -- extra field length              2 bytes
    putWord16le 20
    -- file name (variable size)
    putByteString entryName
    -- extra field (variable size)
    -- This is the Zip64 field. See 4.5.3, above.
    -- 0x0001     2 bytes    Tag for this "extra" block type
    putWord16le 0x0001
    -- Size       2 bytes    Size of this "extra" block
    putWord16le 16
    -- Original
    -- Size       8 bytes    Original uncompressed file size
    putWord64le usize
    -- Compressed
    -- Size       8 bytes    Size of compressed data
    putWord64le csize

-- | Everything after the entry's data, given its CRC-32, uncompressed size, and compressed size.
--
-- @
--   4.3.6 Overall .ZIP file format:
--
--      [...]
--      [central directory header 1]
--      .
--      .
--      .
--      [central directory header n]
--      [zip64 end of central directory record]
--      [zip64 end of central directory locator]
--      [end of central directory record]
-- @
centralDirectory :: Word32 -> Word64 -> Word64 -> Put
centralDirectory ecrc usize csize = do
    putLazyByteString entry
    when (offset >= inZip64) $ do
        -- 4.3.14  Zip64 end of central directory record

        -- zip64 end of central dir
        -- signature                       4 bytes  (0x06064b50)
        putWord32le 0x06064b50
        -- size of zip64 end of central
        -- directory record                8 bytes
        -- "SHOULD be the size of the remaining record and SHOULD NOT include the leading 12 bytes."
        putWord64le 44
        -- version made by                 2 bytes
        putWord16le madeBy
        -- version needed to extract       2 bytes
        putWord16le 45
        -- number of this disk             4 bytes
        putWord32le 0
        -- number of the disk with the
        -- start of the central directory  4 bytes
        putWord32le 0
        -- total number of entries in the
        -- central directory on this disk  8 bytes
        putWord64le 1
        -- total number of entries in the
        -- central directory               8 bytes
        putWord64le 1
        -- size of the central directory   8 bytes
        putWord64le entrySize
        -- offset of start of central
        -- directory with respect to
        -- the starting disk number        8 bytes
        putWord64le offset
        -- zip64 extensible data sector    (variable size)

        -- 4.3.15 Zip64 end of central directory locator

        -- zip64 end of central dir locator
        -- signature                       4 bytes  (0x07064b50)
        putWord32le 0x07064b50
        -- number of the disk with the
        -- start of the zip64 end of
        -- central directory               4 bytes
        putWord32le 0
        -- relative offset of the zip64
        -- end of central directory record 8 bytes
        putWord64le $ offset + entrySize
        -- total number of disks           4 bytes
        putWord32le 1
    -- 4.3.16  End of central directory record:

    -- end of central dir signature    4 bytes  (0x06054b50)
    putWord32le 0x06054b50 -- 'PK56'
    -- number of this disk             2 bytes
    putWord16le 0
    -- number of the disk with the
    -- start of the central directory  2 bytes
    putWord16le 0
    -- total number of entries in the
    -- central directory on this disk  2 bytes
    putWord16le 1
    -- total number of entries in
    -- the central directory           2 bytes
    putWord16le 1
    -- size of the central directory   4 bytes
    putWord32le $ fromIntegral entrySize
    -- offset of start of central
    -- directory with respect to
    -- the starting disk number        4 bytes
    putWord32le $ clamp offset
    -- .ZIP file comment length        2 bytes
    putWord16le . fromIntegral $ BS.length archiveComment
    -- .ZIP file comment       (variable size)
    putByteString archiveComment
    where
        clamp :: Word64 -> Word32
        clamp = fromIntegral . min inZip64
        -- 4.4.2.1 The upper byte indicates the compatibility of the file
        -- attribute information. (3 - UNIX)
        -- 4.4.2.3 The lower byte indicates the ZIP specification version
        -- (the version of this document) supported by the software
        -- used to encode the file. (45 - version 4.5)
        madeBy = 0x032d :: Word16
        offset = fromIntegral (BL.length . runPut $ localHeader ecrc usize csize) + csize
        entrySize = fromIntegral $ BL.length entry
        -- Unlike the local header, this must only have the sizes that don't fit in 32 bits.
        -- See 4.5.3, above.
        big = filter (>= inZip64) [usize, csize]
        extra = runPut . unless (null big) $ do
            -- 0x0001     2 bytes    Tag for this "extra" block type
            putWord16le 0x0001
            -- Size       2 bytes    Size of this "extra" block
            putWord16le . fromIntegral $ 8 * length big
            -- Original
            -- Size       8 bytes    Original uncompressed file size
            -- Compressed
            -- Size       8 bytes    Size of compressed data
            mapM_ putWord64le big
        -- 4.3.12  Central directory structure:
        entry = runPut $ do
            -- central file header signature   4 bytes  (0x02014b50)
            putWord32le 0x02014b50 -- 'PK12'
            -- version made by                 2 bytes
            putWord16le madeBy
            -- version needed to extract, through crc-32
            putCommon ecrc
            -- compressed size                 4 bytes
            putWord32le $ clamp csize
            -- uncompressed size               4 bytes
            putWord32le $ clamp usize
            -- file name length                2 bytes
            putWord16le . fromIntegral $ BS.length entryName
            -- extra field length              2 bytes
            putWord16le . fromIntegral $ BL.length extra
            -- file comment length             2 bytes
            putWord16le 0
            -- disk number start               2 bytes
            putWord16le 0
            -- internal file attributes        2 bytes
            putWord16le 0
            -- external file attributes        4 bytes
            putWord32le $ 0o100600 `shiftL` 16 -- A regular file, rw-------
            -- relative offset of local header 4 bytes
            putWord32le 0
            -- file name (variable size)
            putByteString entryName
            -- extra field (variable size)
            putLazyByteString extra
            -- file comment (variable size)

-- | Writes a ZIP archive with a single entry. The handle must be seekable, and at the start of its file.
writeZip :: Handle -> Producer ByteString IO () -> IO ()
writeZip h src = do
    seekable <- hIsSeekable h
    let noseek = "ZIP output must be seekable - are we writing to a pipe?" :: String
    unless seekable . ioError $
        IOError (Just h) IllegalOperation "writeZip" noseek Nothing Nothing
    emit $ localHeader 0 0 0
    (csize, (usize, (ecrc, ()))) <- runEffect $
        withLength (deflate . withLength $ withCrc src) >-> PByte.toHandle h
    emit $ centralDirectory ecrc usize csize
    hSeek h AbsoluteSeek 0
    emit $ localHeader ecrc usize csize
    where emit = BL.hPut h . runPut
