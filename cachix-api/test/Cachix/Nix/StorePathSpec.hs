module Cachix.Nix.StorePathSpec where

import Cachix.Nix.StorePath
import Data.Aeson (eitherDecodeFileStrict, encode)
import qualified Data.ByteString as BS
import Protolude hiding (hash)
import Test.Hspec

-- | The hash part that the store path tests of Nix use.
hashPart :: Text
hashPart = "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q"

-- | Names from the @TEST_DONT_PARSE@ cases in @src/libstore-tests/path.cc@ in Nix.
badNames :: [Text]
badNames = ["", "&*()", "**", "*,foo", "foo,*", "foo!o", ".", "..", "..-1", ".-1", "..-a", ".-a", "a/b"]

-- | Names from the @TEST_DO_PARSE@ cases in @src/libstore-tests/path.cc@ in Nix.
goodNames :: [Text]
goodNames = ["02345", "foo", "FOO", "foo+bar", "foo-dev", "foo_bar", "foo.txt", "foo?why", "foo=foo", ".gitignore", "...a", "...1", "...-", "..."]

spec :: Spec
spec = do
  describe "parseStorePathName" $ do
    let valid = isJust . parseStorePathName

    for_ badNames $ \name ->
      it ("rejects " <> show name <> ", as Nix does") $
        valid name `shouldBe` False

    for_ goodNames $ \name ->
      it ("accepts " <> show name <> ", as Nix does") $
        valid name `shouldBe` True

    it "accepts a leading dot that is not . or .. before a dash" $ do
      valid ".foo" `shouldBe` True
      valid "..foo" `shouldBe` True
      valid ".foo-bar" `shouldBe` True

    it "accepts at most StorePath::MaxNameLen (211) characters" $ do
      valid (toS (replicate 211 'a')) `shouldBe` True
      valid (toS (replicate 212 'a')) `shouldBe` False

    it "rejects whitespace, control and non-ASCII characters" $
      for_ ["a b", "a\tb", "a\nb", "a\0b", "caf\233", "a:b", "a\\b"] $ \name ->
        valid name `shouldBe` False

  describe "parseOutputName" $
    -- Nix checks output names with checkName, as for store path names.
    it "has the rules of store path names" $
      for_ (badNames <> goodNames) $ \name ->
        isJust (parseOutputName name) `shouldBe` isJust (parseStorePathName name)

  describe "parseBasename" $ do
    let parse = parseBasename

    it "parses the store path from the JSON tests of Nix" $ do
      decoded <- eitherDecodeFileStrict "test/data/nix/store-path/simple.json"
      (renderBasename <$> decoded) `shouldBe` Right "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo.drv"
      (encode <$> decoded) `shouldBe` Right "\"g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo.drv\""

    it "parses StorePath::dummy of Nix" $
      (renderBasename <$> parse "ffffffffffffffffffffffffffffffff-x") `shouldBe` Just "ffffffffffffffffffffffffffffffff-x"

    it "splits the hash part and the name" $ do
      let parsed = parse (hashPart <> "-hello-2.12")
      (renderStorePathHashPart . basenameHash <$> parsed) `shouldBe` Just hashPart
      (renderStorePathName . basenameName <$> parsed) `shouldBe` Just "hello-2.12"

    it "rejects the names that Nix rejects" $
      for_ badNames $ \name ->
        parse (hashPart <> "-" <> name) `shouldBe` Nothing

    it "accepts the names that Nix accepts" $
      for_ goodNames $ \name ->
        (renderBasename <$> parse (hashPart <> "-" <> name)) `shouldBe` Just (hashPart <> "-" <> name)

    it "rejects a hash part with a letter that Nix32 omits" $
      for_ ("eotu" :: [Char]) $ \c ->
        parse (toS (c : drop 1 (toS hashPart)) <> "-hello") `shouldBe` Nothing

    it "rejects a short or a long hash part" $ do
      parse "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3-hello" `shouldBe` Nothing
      parse "g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3qq-hello" `shouldBe` Nothing

    it "rejects a hash part that is not followed by a dash" $
      parse (hashPart <> "_hello") `shouldBe` Nothing

    it "rejects a missing name" $ do
      parse hashPart `shouldBe` Nothing
      parse (hashPart <> "-") `shouldBe` Nothing

    -- The JSON format of Nix (store-path-v1) has no store directory.
    it "rejects a full store path" $
      parse ("/nix/store/" <> hashPart <> "-hello") `shouldBe` Nothing

  describe "parseDerivationBasename" $ do
    it "accepts a basename that ends in .drv" $
      (renderDerivationBasename <$> parseDerivationBasename (hashPart <> "-bar.drv")) `shouldBe` Just (hashPart <> "-bar.drv")

    it "rejects a basename that does not end in .drv" $
      for_ ["-bar", "-bar.drv.chroot", "-bar.DRV"] $ \suffix ->
        parseDerivationBasename (hashPart <> suffix) `shouldBe` Nothing

  describe "compressHash" $ do
    it "rejects non-positive sizes instead of indexing out of bounds" $ do
      compressHash 0 "abc" `shouldBe` Left "Expected a positive size for compressHash, got 0"
      compressHash (-1) "abc" `shouldBe` Left "Expected a positive size for compressHash, got -1"

    it "folds bytes modulo the requested size" $
      compressHash 2 (BS.pack [1, 2, 3, 4]) `shouldBe` Right (BS.pack [2, 6])

    it "pads when the digest is shorter than the size" $
      compressHash 4 (BS.pack [1, 2]) `shouldBe` Right (BS.pack [1, 2, 0, 0])

    it "handles an empty digest" $
      compressHash 3 BS.empty `shouldBe` Right (BS.pack [0, 0, 0])

  -- Vectors from Nix 2.36. See doc/manual/source/protocols/store-path.md in
  -- Nix for the fingerprint grammar.
  describe "storePathHashPartOf" $ do
    let hashOf = renderStorePathHashPart . storePathHashPartOf

    -- nix eval --raw --expr 'builtins.toFile "hello" "world"'
    -- printf world | sha256sum
    it "computes the hash part of a text path" $
      hashOf "text:sha256:486ea46224d1bb4fb680f34f7c9ad96a8f24ec88be73ea8e5a6c65260e9cb8a7:/nix/store:hello"
        `shouldBe` "a8pm5wln4zaphc7x9iaqrgm9fravifib"

    -- The output of a fixed-output derivation with outputHashMode = "flat",
    -- outputHashAlgo = "sha256" and outputHash = sha256("hello"), named "fixed".
    -- printf 'fixed:out:sha256:<sha256("hello")>:' | sha256sum
    it "computes the hash part of a flat fixed output" $
      hashOf "output:out:sha256:4da3988121a231b7512f1ed93b4ed3aed56696ea8c169cb9e53bf0e0ea417ba3:/nix/store:fixed"
        `shouldBe` "53ig02hv6412nx42f15vfw57i1l3d28i"

    -- The same derivation with outputHashMode = "recursive", named "rec".
    it "computes the hash part of a recursive SHA-256 fixed output" $
      hashOf "source:sha256:2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824:/nix/store:rec"
        `shouldBe` "9c1cxl3z6k5rrycbskwh7kr7zvviw5ai"
