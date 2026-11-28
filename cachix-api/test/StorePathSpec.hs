module StorePathSpec where

import Cachix.Types.StorePath
import Protolude hiding (hash)
import Test.Hspec

spec :: Spec
spec = describe "StorePath" $ do
  describe "storePathHashPartOf" $
    -- nix eval --raw --expr 'builtins.toFile "hello" "world"'
    -- printf world | sha256sum
    it "computes the hash part that Nix computes for a text path" $
      renderStorePathHashPart (storePathHashPartOf "text:sha256:486ea46224d1bb4fb680f34f7c9ad96a8f24ec88be73ea8e5a6c65260e9cb8a7:/nix/store:hello")
        `shouldBe` "a8pm5wln4zaphc7x9iaqrgm9fravifib"

  describe "parseBasename" $ do
    it "renders what it parses" $
      (renderBasename <$> parseBasename "a8pm5wln4zaphc7x9iaqrgm9fravifib-hello") `shouldBe` Just "a8pm5wln4zaphc7x9iaqrgm9fravifib-hello"

    it "splits the hash part and the name" $ do
      let parsed = parseBasename "a8pm5wln4zaphc7x9iaqrgm9fravifib-hello-2.12"
      (renderStorePathHashPart . basenameHash <$> parsed) `shouldBe` Just "a8pm5wln4zaphc7x9iaqrgm9fravifib"
      (renderStorePathName . basenameName <$> parsed) `shouldBe` Just "hello-2.12"

    it "rejects a short hash part" $
      parseBasename "a8pm5wln4zaphc7x9iaqrgm9fravifi-hello" `shouldBe` Nothing

    it "rejects a long hash part" $
      parseBasename "a8pm5wln4zaphc7x9iaqrgm9fravifibb-hello" `shouldBe` Nothing

    it "rejects a character outside the Nix base-32 alphabet" $
      parseBasename "e8pm5wln4zaphc7x9iaqrgm9fravifib-hello" `shouldBe` Nothing

    it "rejects a missing name" $
      parseBasename "a8pm5wln4zaphc7x9iaqrgm9fravifib" `shouldBe` Nothing

  describe "parseStorePathName" $ do
    let valid = isJust . parseStorePathName

    it "accepts the characters that Nix permits" $
      valid "hello-2.12_+?=" `shouldBe` True

    it "accepts a leading dot, as Nix does" $ do
      valid ".foo" `shouldBe` True
      valid "..foo" `shouldBe` True

    it "rejects the names that Nix rejects" $ do
      valid "" `shouldBe` False
      valid "." `shouldBe` False
      valid ".." `shouldBe` False
      valid ".-foo" `shouldBe` False
      valid "..-foo" `shouldBe` False
      valid "a/b" `shouldBe` False
      valid (toS (replicate 212 'a')) `shouldBe` False

    it "accepts a name of 211 characters" $
      valid (toS (replicate 211 'a')) `shouldBe` True
