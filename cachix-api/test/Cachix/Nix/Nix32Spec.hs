module Cachix.Nix.Nix32Spec where

import qualified Cachix.Nix.Nix32 as Nix32
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Protolude
import Test.Hspec

byteCount :: Int -> Nix32.ByteCount
byteCount = Nix32.ByteCount . fromIntegral

-- | Decode lowercase hexadecimal text.
fromHex :: ByteString -> ByteString
fromHex = BS.pack . pairs . map (fromIntegral . digitToInt) . BS8.unpack
  where
    pairs (high : low : rest) = high * 16 + low : pairs rest
    pairs _ = []

-- | Vectors from @src/nix-functional-tests/hash-convert.sh@ in Nix: digests in
-- base-16 and in Nix32.
vectors :: [([Char], ByteString, Text)]
vectors =
  [ ( "SHA-1",
      "800d59cfcd3c05e900cb4e214be48f6b886a08df",
      "vw46m23bizj4n8afrc0fj19wrp7mj3c0"
    ),
    ( "SHA-256",
      "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
      "1b8m03r63zqhnjf7l5wnldhh7c134ap5vpj0850ymkq1iyzicy5s"
    ),
    ( "SHA-512",
      "204a8fc6dda82f0a0ced7beb8e08a41657c16ef468b228a8279be331a703c33596fd15c13b1b07f9aa1d3bea57789ca031ad85c7a71dd70354ec631238ca3445",
      "12k9jiq29iyqm03swfsgiw5mlqs173qazm3n7daz43infy12pyrcdf30fkk3qwv4yl2ick8yipc2mqnlh48xsvvxl60lbx8vp38yji0"
    )
  ]

spec :: Spec
spec = do
  describe "encode" $
    for_ vectors $ \(name, hex, nix32) ->
      it ("encodes a " <> name <> " digest as Nix does") $
        Nix32.encode (fromHex hex) `shouldBe` nix32

  describe "decode" $ do
    for_ vectors $ \(name, hex, nix32) ->
      it ("decodes a " <> name <> " digest as Nix does") $
        Nix32.decode (byteCount (BS.length (fromHex hex))) nix32 `shouldBe` Right (fromHex hex)

    it "rejects the letters that Nix32 omits" $
      for_ ("eotu" :: [Char]) $ \c ->
        Nix32.decode (byteCount 20) (toS (c : replicate 31 '0')) `shouldBe` Left (Nix32.Nix32InvalidCharacter c 0)

    it "reports the position of an invalid character" $
      Nix32.decode (byteCount 20) "vw46m23bizj4n8afrc0fj19wrp7mj3e0" `shouldBe` Left (Nix32.Nix32InvalidCharacter 'e' 30)

    it "rejects uppercase letters" $
      Nix32.decode (byteCount 20) "VW46M23BIZJ4N8AFRC0FJ19WRP7MJ3C0" `shouldBe` Left (Nix32.Nix32InvalidCharacter 'V' 0)

    it "rejects text of the wrong length" $ do
      Nix32.decode (byteCount 20) "vw46m23bizj4n8afrc0fj19wrp7mj3c" `shouldBe` Left (Nix32.Nix32WrongLength 32 31)
      Nix32.decode (byteCount 20) "vw46m23bizj4n8afrc0fj19wrp7mj3c00" `shouldBe` Left (Nix32.Nix32WrongLength 32 33)

    -- 32 bytes need 52 digits, which hold 260 bits. The 4 extra bits must be 0.
    it "rejects a number that does not fit in the bytes" $
      Nix32.decode (byteCount 32) ("z" <> toS (replicate 51 '0')) `shouldBe` Left (Nix32.Nix32ValueOutOfRange 32)

    it "round-trips the empty byte string" $
      Nix32.decode (byteCount 0) "" `shouldBe` Right ""

  describe "byte order" $
    -- From doc/manual/source/protocols/nix32.md: Nix32 processes the hash
    -- bytes from the end, so the last byte sets the first digits.
    it "writes the last byte first" $ do
      Nix32.encode (BS.pack (1 : replicate 19 0)) `shouldBe` toS (replicate 31 '0' <> "1")
      Nix32.encode (BS.pack (replicate 19 0 <> [0x80])) `shouldBe` "h" <> toS (replicate 31 '0')

  describe "encodedLength" $ do
    it "is the length of the Nix32 text" $
      map (Nix32.encodedLength . byteCount) [20, 32, 64] `shouldBe` [32, 52, 103]

    it "is zero for zero bytes" $
      Nix32.encodedLength (byteCount 0) `shouldBe` 0

    it "accepts counts larger than Int" $
      Nix32.encodedLength (Nix32.ByteCount (fromIntegral (maxBound :: Int) + 1))
        `shouldSatisfy` (> fromIntegral (maxBound :: Int))
