{-# LANGUAGE OverloadedStrings #-}

-- | A deterministic source tarball.
--
--   @morko publish@ must hand the registry the same bytes for the same tree,
--   on every platform, so the archive is written here rather than by whatever
--   @tar@ happens to be on @PATH@.  GNU tar and bsdtar disagree about
--   ordering, ownership, timestamps and compression headers; a tarball is a
--   simple enough format to write directly, and the package manager already
--   relies on an external @tar@ only for extraction.
--
--   The archive is ustar, with PAX records for paths that do not fit, and the
--   gzip wrapper uses stored deflate blocks.  Stored blocks are larger than a
--   compressed stream, but they are the same bytes everywhere and need no
--   compression library; a package is source text, and GitHub's release limit
--   is far away.
--
--   The tree is the project directory minus the things that are not part of a
--   package: @.git@ and @.marran@ directories and every @morko.lock@.  Files
--   are sorted by their archive path, timestamps and ownership are fixed, and
--   a symlink is refused rather than followed or stored.
module Morko.Tar (
  Archive(..),
  TarError(..),
  buildArchive,
  renderTarError
) where

import Control.Exception (IOException, try)
import Data.Bits (complement, shiftR, xor, (.&.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BC
import Data.List (sort, sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word8)
import Numeric (showOct)
import System.Directory
  ( doesDirectoryExist
  , doesFileExist
  , listDirectory
  , pathIsSymbolicLink
  )
import System.FilePath ((</>), splitDirectories, takeFileName)

-- | The bytes to upload and the names they carry, in archive order.
data Archive = Archive
  { archiveBytes :: ByteString
  , archiveEntries :: [Text]
  } deriving (Eq, Show)

data TarError
  = TarSymlink FilePath
  | TarNotRegular FilePath
  | TarIo FilePath Text
  deriving (Eq, Show)

renderTarError :: TarError -> Text
renderTarError err = case err of
  TarSymlink path -> "`" <> T.pack path <> "` is a symlink; a package is a tree of regular files"
  TarNotRegular path -> "`" <> T.pack path <> "` is not a regular file or a directory"
  TarIo path reason -> "cannot read `" <> T.pack path <> "`: " <> reason

-- | Build the archive of one project directory.
buildArchive :: FilePath -> IO (Either TarError Archive)
buildArchive root = do
  there <- doesDirectoryExist root
  if not there
    then pure (Left (TarIo root "it is not a directory"))
    else do
      walked <- walk root ""
      pure $ case walked of
        Left err -> Left err
        Right entries ->
          let ordered = sortOn (TE.encodeUtf8 . entryPath) entries
          in Right
               Archive
                 { archiveBytes = gzipStored (renderTar ordered)
                 , archiveEntries = map entryPath ordered
                 }

data EntryKind = RegularEntry | DirectoryEntry
  deriving (Eq, Show)

data Entry = Entry
  { entryPath :: Text
  , entryKind :: EntryKind
  , entryBytes :: ByteString
  }

-- ---------------------------------------------------------------------------
-- The tree
-- ---------------------------------------------------------------------------

walk :: FilePath -> FilePath -> IO (Either TarError [Entry])
walk directory relative = do
  listed <- try (listDirectory directory) :: IO (Either IOException [String])
  case listed of
    Left failure -> pure (Left (TarIo directory (T.pack (show failure))))
    Right names -> collect directory relative (sort names)
  where
    collect _ _ [] = pure (Right [])
    collect dir rel (name : rest) = do
      let path = dir </> name
          rel' = if null rel then name else rel </> name
      -- The two directories and the lock file are not part of a package, and
      -- the decision is made by name: a `.git` that is a symlink or a file is
      -- still not something to archive, and it should not fail the walk.
      content <-
        if name == ".git" || name == ".marran" || name == "morko.lock"
          then pure (Right [])
          else visit path rel'
      case content of
        Left err -> pure (Left err)
        Right entries -> do
          later <- collect dir rel rest
          pure $ case later of
            Left err -> Left err
            Right rest' -> Right (entries <> rest')

    visit path rel' = do
      linked <- try (pathIsSymbolicLink path) :: IO (Either IOException Bool)
      case linked of
        Left failure -> pure (Left (TarIo path (T.pack (show failure))))
        Right True -> pure (Left (TarSymlink path))
        Right False -> do
          isDirectory <- doesDirectoryExist path
          isFile <- doesFileExist path
          if isDirectory
            then do
              deeper <- walk path rel'
              pure $ case deeper of
                Left err -> Left err
                Right entries ->
                  Right (Entry (archiveDirectory rel') DirectoryEntry BS.empty : entries)
            else if isFile
              then do
                content' <- try (BS.readFile path) :: IO (Either IOException ByteString)
                pure $ case content' of
                  Left failure -> Left (TarIo path (T.pack (show failure)))
                  Right bytes -> Right [Entry (archiveFile rel') RegularEntry bytes]
              else pure (Left (TarNotRegular path))

-- | A path as the archive spells it: `/` separators, no leading `./`, and a
--   trailing slash for a directory.
archiveFile :: FilePath -> Text
archiveFile = T.intercalate "/" . map T.pack . splitDirectories

archiveDirectory :: FilePath -> Text
archiveDirectory path = archiveFile path <> "/"

-- ---------------------------------------------------------------------------
-- ustar
-- ---------------------------------------------------------------------------

renderTar :: [Entry] -> ByteString
renderTar entries = BS.concat (concatMap entryBlocks entries) <> BS.replicate 1024 0

-- | The header or headers one entry needs.  A path that fits ustar's 100-byte
--   name and 155-byte prefix gets one header; a longer one gets a PAX header
--   in front of it.
entryBlocks :: Entry -> [ByteString]
entryBlocks entry =
  case splitUstar pathBytes of
    Just (prefix, name) -> [renderEntry name prefix]
    Nothing ->
      let record = paxRecord "path" (entryPath entry)
          paxName = TE.encodeUtf8 ("PaxHeaders.0/" <> T.take 80 (T.pack (takeFileName (T.unpack (entryPath entry)))))
      in [ paxBlock paxName record
         , renderEntry (BS.take 100 pathBytes) ""
         ]
  where
    pathBytes = TE.encodeUtf8 (entryPath entry)

    renderEntry name prefix = case entryKind entry of
      DirectoryEntry -> headerBytes 53 0 name prefix
      RegularEntry ->
        headerBytes 48 (fromIntegral (BS.length (entryBytes entry))) name prefix
          <> entryBytes entry
          <> padding (entryBytes entry)

paxBlock :: ByteString -> ByteString -> ByteString
paxBlock name record =
  headerBytes 120 (fromIntegral (BS.length record)) name "" <> record <> padding record

-- | The name and prefix fields, as bytes, if the path fits ustar.
splitUstar :: ByteString -> Maybe (ByteString, ByteString)
splitUstar name
  | BS.length name <= 100 = Just ("", name)
  | otherwise =
      case [ i | i <- [BS.length name - 1, BS.length name - 2 .. 0]
               , BS.index name i == 47
               , BS.length (BS.take i name) <= 155
               , BS.length (BS.drop (i + 1) name) <= 100
               , i + 1 < BS.length name
               ] of
        (i : _) -> Just (BS.take i name, BS.drop (i + 1) name)
        [] -> Nothing

headerBytes :: Word8 -> Integer -> ByteString -> ByteString -> ByteString
headerBytes typeflag size name prefix =
  let blank =
        BS.replicate 512 0
          `put` (0, nameField name)
          `put` (100, mode)
          `put` (108, octalField 8 0)
          `put` (116, octalField 8 0)
          `put` (124, octalField 12 size)
          `put` (136, octalField 12 0)
          `put` (148, BS.replicate 8 32)
          `put` (156, BS.singleton typeflag)
          `put` (257, "ustar\0")
          `put` (263, "00")
          `put` (265, BS.replicate 32 0)
          `put` (297, BS.replicate 32 0)
          `put` (329, octalField 8 0)
          `put` (337, octalField 8 0)
          `put` (345, prefixField prefix)
      checksum = BS.foldl' (\acc byte -> acc + fromIntegral byte) (0 :: Integer) blank
  in blank `put` (148, checksumField checksum)
  where
    mode
      | typeflag == 53 = "0000755\0"
      | otherwise = "0000644\0"

put :: ByteString -> (Int, ByteString) -> ByteString
put header (offset, value) =
  if BS.length value > 512 - offset
    then header
    else BS.take offset header <> value <> BS.drop (offset + BS.length value) header

nameField :: ByteString -> ByteString
nameField = pad 100

prefixField :: ByteString -> ByteString
prefixField = pad 155

pad :: Int -> ByteString -> ByteString
pad width bytes = BS.take width (bytes <> BS.replicate width 0)

octalField :: Int -> Integer -> ByteString
octalField width value =
  let digits = showOct value ""
  in BC.pack (replicate (width - 1 - length digits) '0' <> digits) <> "\0"

checksumField :: Integer -> ByteString
checksumField value =
  let digits = showOct value ""
  in BC.pack (replicate (6 - length digits) '0' <> digits) <> "\0 "

padding :: ByteString -> ByteString
padding body =
  let remainder = BS.length body `mod` 512
  in if remainder == 0 then BS.empty else BS.replicate (512 - remainder) 0

-- | One PAX extended record: its own length, a space, the key, the value and
--   a newline.  The length counts its own digits, so it is solved for rather
--   than guessed.
paxRecord :: Text -> Text -> ByteString
paxRecord key value =
  let body = key <> "=" <> value <> "\n"
      payload = TE.encodeUtf8 body
      settle n =
        let width = BS.length payload + 1 + length (show n)
        in if width == n then n else settle width
      total = settle (BS.length payload + 2)
  in TE.encodeUtf8 (T.pack (show total) <> " " <> body)

-- ---------------------------------------------------------------------------
-- gzip, with stored blocks
-- ---------------------------------------------------------------------------

gzipStored :: ByteString -> ByteString
gzipStored input =
  BS.concat
    [ BS.pack [0x1f, 0x8b, 0x08, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0xff]
    , blocks
    , word32LE (crc32 input)
    , word32LE (fromIntegral (BS.length input))
    ]
  where
    pieces = chunks 65535 input
    count = length pieces
    blocks
      | null pieces = storedBlock True BS.empty
      | otherwise =
          BS.concat
            [ storedBlock (index == count - 1) piece
            | (index, piece) <- zip [0 :: Int ..] pieces
            ]

storedBlock :: Bool -> ByteString -> ByteString
storedBlock final piece =
  let header = if final then 0x01 else 0x00
      size = BS.length piece
  in BS.singleton header
       <> word16LE (fromIntegral size)
       <> word16LE (complement (fromIntegral size :: Word32) .&. 0xffff)
       <> piece

chunks :: Int -> ByteString -> [ByteString]
chunks size bytes
  | BS.null bytes = []
  | otherwise = BS.take size bytes : chunks size (BS.drop size bytes)

word16LE :: Word32 -> ByteString
word16LE n = BS.pack [byte 0, byte 8]
  where
    byte shift = fromIntegral ((n `shiftR` shift) .&. 0xff) :: Word8

word32LE :: Word32 -> ByteString
word32LE n = BS.pack [byte 0, byte 8, byte 16, byte 24]
  where
    byte shift = fromIntegral ((n `shiftR` shift) .&. 0xff) :: Word8

crc32 :: ByteString -> Word32
crc32 bytes = complement (BS.foldl' step 0xffffffff bytes)
  where
    step crc byte =
      let start = crc `xor` fromIntegral byte
      in foldl
           (\value _ ->
              if value .&. 1 /= 0
                then (value `shiftR` 1) `xor` 0xedb88320
                else value `shiftR` 1)
           start
           [1 .. 8 :: Int]
