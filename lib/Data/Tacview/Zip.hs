module Data.Tacview.Zip where

import Codec.Compression.Zlib.Internal
import Control.Applicative
import Control.Exception (throwIO)
import Control.Monad
import Control.Monad.Trans.State.Strict
import Data.Binary.Get
import Data.Bits
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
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
        known len = if streamed && len == 0 then Nothing else Just len
    -- compression method              2 bytes
    method <- getWord16le >>= \case
        0 -> pure Stored
        8 -> pure Deflated
        _ -> fail "ZIP entry isn't Stored or Deflated"
    -- last mod file time              2 bytes
    -- last mod file date              2 bytes
    -- crc-32                          4 bytes
    skip 8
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
            FileEntry method (known $ fromIntegral csize) (known $ fromIntegral usize)
        Just z64 -> do
            -- Some writers include the Zip64 field even when the 32-bit sizes are valid.
            -- The standard forbids this, but life is chaos.
            let pick size32 size64 = if size32 == 0xFFFFFFFF then size64 else fromIntegral size32
            pure $ FileEntry method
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

-- | Whether we got all of an entry, or the file ended first.
data Ending = Complete | Truncated deriving stock (Eq, Show)

-- | Yields the given number of bytes.
stored :: Word64 -> Producer ByteString IO r -> Producer ByteString IO Ending
stored 0 _ = pure Complete
stored n p = lift (next p) >>= \case
    Left _ -> pure Truncated
    Right (buf, pNext)
        | len <= n -> yield buf >> stored (n - len) pNext
        | otherwise -> yield (BS.take (fromIntegral n) buf) >> pure Complete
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
                        -- but `pipes` treats this as a normal occurance. Keep movin'.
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
            Just clen -> act (stored clen rest) ulen
            -- Deflate marks its own end, but nothing marks the end of stored data.
            Nothing -> bail "Can't read a streamed ZIP entry that is Stored without a length"
        Deflated -> act (fst <$> inflate rest) ulen

zipError :: FilePath -> Handle -> String -> IO a
zipError fp h e = ioError $ IOError (Just h) ProtocolError "" e Nothing (Just fp)
