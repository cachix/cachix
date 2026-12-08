-- | The base-32 encoding that Nix uses for store path hashes.
--
-- Port of @nix::base32@ in Nix @src/libutil/base-n.cc@.
-- Nix reads the bytes as a little-endian number and writes its base-32 digits
-- from the most significant to the least significant.
module Cachix.Types.Nix32
  ( encode,
    decode,
    encodedLength,
  )
where

import qualified Data.ByteString as BS
import qualified Data.Text as Text
import Protolude

-- | Encode bytes in Nix base-32.
encode :: ByteString -> Text
encode bytes =
  Text.pack [digit (number `shiftR` (5 * i) .&. 31) | i <- [encodedLength (BS.length bytes) - 1, encodedLength (BS.length bytes) - 2 .. 0]]
  where
    number = BS.foldr' (\byte acc -> acc `shiftL` 8 .|. fromIntegral byte) (0 :: Integer) bytes
    digit i = Text.index alphabet (fromIntegral i)

-- | Decode Nix base-32 text to exactly @byteCount@ bytes.
-- 'Nothing' if the text has the wrong length, has a character outside the
-- alphabet or encodes a number that does not fit in @byteCount@ bytes.
decode :: Int -> Text -> Maybe ByteString
decode byteCount encoded = do
  guard (Text.length encoded == encodedLength byteCount)
  digits <- traverse (\c -> Text.findIndex (== c) alphabet) (Text.unpack encoded)
  let number = foldl' (\acc d -> acc `shiftL` 5 .|. fromIntegral d) (0 :: Integer) digits
  guard (number < bit (byteCount * 8))
  pure $ BS.pack [fromIntegral (number `shiftR` (8 * offset)) | offset <- [0 .. byteCount - 1]]

-- | The number of characters that encode @byteCount@ bytes.
encodedLength :: Int -> Int
encodedLength byteCount = (byteCount * 8 - 1) `div` 5 + 1

-- | Nix omits the letters e, o, u and t.
alphabet :: Text
alphabet = "0123456789abcdfghijklmnpqrsvwxyz"
