{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module PushSpec where

import Cachix.Client.Command.Push (pushSummary)
import Cachix.Client.Env qualified as Env
import Cachix.Client.OptionsParser (defaultPushOptions)
import Cachix.Client.Push
import Cachix.Daemon.Push qualified as Daemon.Push
import Cachix.Types.BinaryCache qualified as BinaryCache
import Cachix.Types.NarInfoCreate qualified as Api
import Cachix.Types.Permission (Permission (Write))
import Data.Set qualified as Set
import Hercules.CNix qualified as CNix
import Hercules.CNix.Encapsulation (HasEncapsulation (..))
import Hercules.CNix.Store (Store (..), StorePath)
import Hercules.CNix.Store.Context qualified as CNix.Context
import Language.C.Inline.Cpp qualified as C
import Language.C.Inline.Cpp.Exception qualified as C
import Nix.NarInfo qualified as NarInfo
import Protolude
import Servant.Auth.Client (Token (Token))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

C.context CNix.Context.context

C.include "<nix/store/store-api.hh>"

C.include "<nix/util/serialise.hh>"

C.verbatim "typedef nix::ref<nix::Store> refStore;"

spec :: Spec
spec = beforeAll_ CNix.init $ describe "Push" $ do
  describe "pushSummary" $
    it "doesn't claim that skipped paths are all on Cachix" $
      pushSummary 1 0 `shouldBe` "Nothing to push - all store paths are already on Cachix or an upstream cache."

  describe "newPathInfoFromStorePath" $
    it "reads the content address of a fixed-output path" $
      withTempStore $ \store -> do
        storePath <- addFlatTextToStore store "hello" "hello"
        pathInfo <- newPathInfoFromStorePath store storePath
        piCa pathInfo `shouldBe` Just helloCA

  describe "newPathInfoFromNarInfo" $ do
    it "copies the content address" $ do
      pathInfo <- newPathInfoFromNarInfo (narInfo (Just helloCA))
      piCa pathInfo `shouldBe` Just helloCA

    it "leaves the content address empty when the narinfo has none" $ do
      pathInfo <- newPathInfoFromNarInfo (narInfo Nothing)
      piCa pathInfo `shouldBe` Nothing

  describe "newNarInfoCreate" $
    it "sends the content address of the path" $
      withTempStore $ \store -> do
        storePath <- addFlatTextToStore store "hello" "hello"
        pathInfo <- newPathInfoFromStorePath store storePath
        clientEnv <- Env.createClientEnv =<< Env.defaultCachixOptions
        let pushParams = Daemon.Push.newPushParams store clientEnv testCache (PushToken (Token "test")) defaultPushOptions
        nic <- newNarInfoCreate pushParams storePath pathInfo (uploadDetails pathInfo)
        Api.cCa nic `shouldBe` Just helloCA
  where
    uploadDetails pathInfo =
      UploadNarDetails
        { undNarSize = piNarSize pathInfo,
          undNarHash = piNarHash pathInfo,
          undFileSize = piNarSize pathInfo,
          undFileHash = "sha256:094qif9n4cq4fdg459qzbhg1c6wywawwaaivx0k0x8xhbyx4vwic"
        }

-- | The CA of the flat file "hello".
helloCA :: Text
helloCA = "fixed:sha256:094qif9n4cq4fdg459qzbhg1c6wywawwaaivx0k0x8xhbyx4vwic"

narInfo :: Maybe Text -> NarInfo.SimpleNarInfo
narInfo ca =
  NarInfo.NarInfo
    { NarInfo.storePath = "/nix/store/3fhdhfqli6qm669f7sz8d8v6xz24zrqc-hello",
      NarInfo.url = "nar/hello.nar",
      NarInfo.compression = "none",
      NarInfo.fileHash = "sha256:0000000000000000000000000000000000000000000000000000",
      NarInfo.fileSize = 0,
      NarInfo.narHash = "sha256:0000000000000000000000000000000000000000000000000000",
      NarInfo.narSize = 0,
      NarInfo.references = Set.empty,
      NarInfo.deriver = Nothing,
      NarInfo.system = Nothing,
      NarInfo.sig = Nothing,
      NarInfo.ca = ca
    }

addFlatTextToStore :: Store -> ByteString -> ByteString -> IO StorePath
addFlatTextToStore (Store store) name contents =
  moveToForeignPtrWrapper
    =<< [C.throwBlock| nix::StorePath * {
      std::string data($bs-ptr:contents, $bs-len:contents);
      nix::StringSource source(data);
      return new nix::StorePath((*$(refStore* store))->addToStoreFromDump(
        source,
        std::string($bs-ptr:name, $bs-len:name),
        nix::FileSerialisationMethod::Flat,
        nix::ContentAddressMethod::Raw::Flat,
        nix::HashAlgorithm::SHA256));
    }|]

withTempStore :: (Store -> IO a) -> IO a
withTempStore f =
  withSystemTempDirectory "cachix-push-test-store" $ \d ->
    CNix.withStoreFromURI (toS d) f

testCache :: BinaryCache.BinaryCache
testCache =
  BinaryCache.BinaryCache
    { BinaryCache.name = "test",
      BinaryCache.uri = "https://test.cachix.org",
      BinaryCache.isPublic = True,
      BinaryCache.publicSigningKeys = [],
      BinaryCache.githubUsername = "",
      BinaryCache.permission = Write,
      BinaryCache.preferredCompressionMethod = BinaryCache.ZSTD
    }
