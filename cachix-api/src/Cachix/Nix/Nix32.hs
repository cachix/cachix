-- | The base-32 encoding that Nix uses for store path hashes.
--
-- Port of @nix::base32@ in Nix @src/libutil/base-n.cc@.
-- Nix reads the bytes as a little-endian number and writes its base-32 digits
-- from the most significant to the least significant.
module Cachix.Nix.Nix32
  ( encode,
    decode,
    encodedLength,
    ByteCount (..),
    Nix32Error (..),
    renderNix32Error,
  )
where

import qualified Data.ByteString as BS
import qualified Data.Text as Text
import Numeric.Natural (Natural)
import Protolude

-- | A non-negative number of bytes to encode or decode.
newtype ByteCount = ByteCount {unByteCount :: Natural}
  deriving stock (Eq, Ord, Show)

-- | Why a Nix base-32 string could not be decoded.
data Nix32Error
  = Nix32WrongLength
      { expectedLength :: Natural,
        actualLength :: Natural
      }
  | Nix32InvalidCharacter
      { invalidCharacter :: Char,
        characterPosition :: Natural
      }
  | Nix32ValueOutOfRange
      { byteCount :: Natural
      }
  deriving stock (Eq, Show)

-- | A human-readable description of a 'Nix32Error'.
renderNix32Error :: Nix32Error -> Text
renderNix32Error = \case
  Nix32WrongLength expected actual ->
    "expected " <> show expected <> " Nix32 characters, got " <> show actual
  Nix32InvalidCharacter character position ->
    "invalid Nix32 character " <> Text.singleton character <> " at position " <> show position
  Nix32ValueOutOfRange count ->
    "Nix32 value does not fit in " <> show count <> " bytes"

-- | Encode bytes in Nix base-32.
encode :: ByteString -> Text
encode bytes
  | BS.null bytes = ""
  | otherwise =
      Text.pack
        [ digit ((number `shiftR` (5 * i)) .&. 31)
        | i <- [fromIntegral length' - 1, fromIntegral length' - 2 .. 0 :: Int]
        ]
  where
    number = BS.foldr' (\byte acc -> acc `shiftL` 8 .|. fromIntegral byte) (0 :: Integer) bytes
    length' = encodedLength (ByteCount (fromIntegral (BS.length bytes)))
    digit :: Integer -> Char
    digit i = Text.index alphabet (fromIntegral i)

-- | Decode Nix base-32 text to exactly @byteCount@ bytes.
--
-- Returns a structured error if the text has the wrong length, contains a
-- character outside the alphabet or encodes a number that does not fit in
-- @byteCount@ bytes.
decode :: ByteCount -> Text -> Either Nix32Error ByteString
decode (ByteCount byteCount) encoded
  | actualLength /= expectedLength = Left (Nix32WrongLength expectedLength actualLength)
  | otherwise = do
      digits <- traverse parseDigit (zip [0 :: Natural ..] (Text.unpack encoded))
      let number = foldl' (\acc d -> acc `shiftL` 5 .|. fromIntegral d) (0 :: Integer) digits
      case toInt byteCount of
        Nothing -> Left (Nix32ValueOutOfRange byteCount)
        Just count
          | numberFits byteCount expectedLength digits ->
              Right (BS.pack (take count (unpackBytes number)))
          | otherwise -> Left (Nix32ValueOutOfRange byteCount)
  where
    expectedLength = encodedLength (ByteCount byteCount)
    actualLength = fromIntegral (Text.length encoded) :: Natural

    parseDigit (position, character) =
      case Text.findIndex (== character) alphabet of
        Just digit -> Right digit
        Nothing -> Left (Nix32InvalidCharacter character position)

-- | Nix's encoding uses @ceil(8 * bytes / 5)@ base-32 digits.
encodedLength :: ByteCount -> Natural
encodedLength (ByteCount byteCount) = (byteCount * 8 + 4) `div` 5

-- | A decoded number fits in @byteCount@ bytes when the unused high bits of
-- its most-significant base-32 digit are zero.
numberFits :: Natural -> Natural -> [Int] -> Bool
numberFits 0 0 [] = True
numberFits byteCount expectedLength (mostSignificant : _) =
  let extraBits = 5 * expectedLength - 8 * byteCount
   in extraBits <= 4
        && mostSignificant < (2 :: Int) ^ (5 - fromIntegral extraBits :: Int)
numberFits _ _ [] = False

toInt :: Natural -> Maybe Int
toInt value
  | value <= fromIntegral (maxBound :: Int) = Just (fromIntegral value)
  | otherwise = Nothing

-- | Unpack an integer as little-endian bytes without overflowing the shift.
unpackBytes :: Integer -> [Word8]
unpackBytes value = fromIntegral (value .&. 0xff) : unpackBytes (value `shiftR` 8)

-- | Nix omits the letters e, o, u and t.
alphabet :: Text
alphabet = "0123456789abcdfghijklmnpqrsvwxyz"
