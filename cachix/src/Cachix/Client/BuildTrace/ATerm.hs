{-# LANGUAGE DuplicateRecordFields #-}

-- | Pure Nix ATerm derivation parser, renderer, placeholder calculator, and
-- in-memory derivation resolver.
--
-- Operates on raw 'ByteString' payloads so non-UTF-8 bytes permitted in Nix
-- derivation arguments and environment variables are preserved byte-for-byte.
module Cachix.Client.BuildTrace.ATerm
  ( DrvOutput (..),
    InputDrvNode (..),
    ParsedDrv (..),
    parseATermDrvBytes,
    parseATermDrv,
    renderATermDrvBytes,
    renderATermDrv,
    outputPathName,
    downstreamPlaceholder,
    computedPlaceholder,
    resolveDerivationInMemory,
  )
where

import Cachix.Nix.Nix32 qualified as Nix32
import Cachix.Nix.StorePath
  ( Basename,
    DerivationBasename,
    OutputName,
    basenameName,
    derivationBasename,
    derivationBasenameHash,
    makeBasename,
    parseBasename,
    parseDerivationBasename,
    parseOutputName,
    parseStorePathName,
    renderBasename,
    renderOutputName,
    renderStorePathHashPart,
    renderStorePathName,
    storePathHashPartOf,
  )
import Control.Monad.Fail qualified as Fail
import Crypto.Hash qualified as Crypto
import Data.Attoparsec.ByteString.Char8 qualified as A
import Data.ByteArray qualified as BA
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BSL
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Protolude hiding (hash, toS)
import Protolude.Conv (toS)
import System.FilePath (takeFileName)

data DrvOutput
  = -- | Classic input-addressed output with a known store path.
    DrvOutInputAddressed ByteString
  | -- | Fixed-output derivation with known store path (may be empty if omitted),
    -- hash algorithm (e.g. @"r:sha256"@), and expected hash digest.
    DrvOutCAFixed ByteString ByteString ByteString
  | -- | Floating content-addressed output with hash algorithm (e.g. @"r:sha256"@).
    DrvOutCAFloating ByteString
  | -- | Deferred input-addressed output (depends on CA inputs; path computed after resolution).
    DrvOutDeferred
  deriving stock (Eq, Show)

data InputDrvNode = InputDrvNode
  { nodeOutputs :: Set OutputName,
    nodeChildren :: Map OutputName InputDrvNode
  }
  deriving stock (Eq, Show)

data ParsedDrv = ParsedDrv
  { drvOutputs :: Map OutputName DrvOutput,
    drvInputDrvs :: Map FilePath InputDrvNode,
    drvInputSrcs :: Set FilePath,
    drvPlatform :: ByteString,
    drvBuilder :: ByteString,
    drvArgs :: [ByteString],
    drvEnv :: Map ByteString ByteString
  }
  deriving stock (Eq, Show)

-- | Parse a Nix ATerm derivation (@Derive(...)@ or @DrvWithVersion(...)@) from
-- raw bytes.
parseATermDrvBytes :: ByteString -> Either Text ParsedDrv
parseATermDrvBytes input = first toS $ A.parseOnly (pDrv <* A.skipSpace <* A.endOfInput) input
  where
    pDrv = pStandardDrv <|> pVersionedDrv

    pStandardDrv = do
      _ <- A.string "Derive("
      outputs <- pList pOutput <* A.char ','
      inputDrvs <- pList pSimpleInputDrv <* A.char ','
      inputSrcs <- pList pString <* A.char ','
      platform <- pString <* A.char ','
      builder <- pString <* A.char ','
      args <- pList pString <* A.char ','
      env <- pList pEnvPair <* A.char ')'
      pure
        ParsedDrv
          { drvOutputs = Map.fromList outputs,
            drvInputDrvs = Map.fromList inputDrvs,
            drvInputSrcs = Set.fromList (map toFilePath inputSrcs),
            drvPlatform = platform,
            drvBuilder = builder,
            drvArgs = args,
            drvEnv = Map.fromList env
          }

    pVersionedDrv = do
      _ <- A.string "DrvWithVersion("
      _version <- pString <* A.char ','
      outputs <- pList pOutput <* A.char ','
      inputDrvs <- pList pTreeInputDrv <* A.char ','
      inputSrcs <- pList pString <* A.char ','
      platform <- pString <* A.char ','
      builder <- pString <* A.char ','
      args <- pList pString <* A.char ','
      env <- pList pEnvPair <* A.char ')'
      pure
        ParsedDrv
          { drvOutputs = Map.fromList outputs,
            drvInputDrvs = Map.fromList inputDrvs,
            drvInputSrcs = Set.fromList (map toFilePath inputSrcs),
            drvPlatform = platform,
            drvBuilder = builder,
            drvArgs = args,
            drvEnv = Map.fromList env
          }

    pOutput = do
      _ <- A.char '('
      rawName <- pString <* A.char ','
      path <- pString <* A.char ','
      hashAlgo <- pString <* A.char ','
      hash <- pString <* A.char ')'
      outName <- maybe (Fail.fail "invalid output name") pure (parseOutputName (decodeUtf8With lenientDecode rawName))
      -- Check fixed-output hash BEFORE path because FODs carry both a
      -- deterministic path and (hashAlgo, hash).
      let outType
            | not (BS.null hash) = DrvOutCAFixed path hashAlgo hash
            | not (BS.null path) = DrvOutInputAddressed path
            | not (BS.null hashAlgo) = DrvOutCAFloating hashAlgo
            | otherwise = DrvOutDeferred
      pure (outName, outType)

    pSimpleInputDrv = do
      _ <- A.char '('
      drvPath <- pString <* A.char ','
      rawOuts <- pList pString <* A.char ')'
      outs <- traverse (maybe (Fail.fail "invalid input output name") pure . parseOutputName . decodeUtf8With lenientDecode) rawOuts
      pure (toFilePath drvPath, InputDrvNode (Set.fromList outs) Map.empty)

    pTreeInputDrv = do
      _ <- A.char '('
      drvPath <- pString <* A.char ','
      node <- pInputNode <* A.char ')'
      pure (toFilePath drvPath, node)

    pInputNode = do
      _ <- A.char '('
      rawOuts <- pList pString <* A.char ','
      children <- pList pChildNode <* A.char ')'
      outs <- traverse (maybe (Fail.fail "invalid output name") pure . parseOutputName . decodeUtf8With lenientDecode) rawOuts
      pure (InputDrvNode (Set.fromList outs) (Map.fromList children))

    pChildNode = do
      _ <- A.char '('
      rawOut <- pString <* A.char ','
      child <- pInputNode <* A.char ')'
      outName <- maybe (Fail.fail "invalid child output name") pure (parseOutputName (decodeUtf8With lenientDecode rawOut))
      pure (outName, child)

    pEnvPair = do
      _ <- A.char '('
      k <- pString <* A.char ','
      v <- pString <* A.char ')'
      pure (k, v)

    pList p = A.char '[' *> A.sepBy p (A.char ',') <* A.char ']'

    pString = A.char '"' *> (BS.concat <$> many pChunk) <* A.char '"'
    pChunk = pPlain <|> pEscape
    pPlain = A.takeWhile1 (\c -> c /= '"' && c /= '\\')
    pEscape = do
      _ <- A.char '\\'
      c <- A.anyChar
      pure $ case c of
        'n' -> "\n"
        'r' -> "\r"
        't' -> "\t"
        '\\' -> "\\"
        '"' -> "\""
        other -> BS.singleton (fromIntegral (ord other))

    toFilePath :: ByteString -> FilePath
    toFilePath = toS . decodeUtf8With lenientDecode

-- | Convenience wrapper for UTF-8 'Text' inputs (used in tests).
parseATermDrv :: Text -> Either Text ParsedDrv
parseATermDrv = parseATermDrvBytes . encodeUtf8

-- | Serialize a derivation in exact Nix ATerm byte format (@Derive(...)@ for
-- basic/classic derivations, @DrvWithVersion("xp-dyn-drv",...)@ when dynamic
-- derivation children are present).
renderATermDrvBytes :: ParsedDrv -> ByteString
renderATermDrvBytes ParsedDrv {..} =
  BSL.toStrict . BB.toLazyByteString $
    if hasDynamic
      then
        BB.byteString "DrvWithVersion(\"xp-dyn-drv\",["
          <> renderedOutputs
          <> BB.byteString "],["
          <> intercalateB "," (map renderTreeInputDrv (Map.toAscList drvInputDrvs))
          <> BB.byteString "],"
          <> rest
      else
        BB.byteString "Derive(["
          <> renderedOutputs
          <> BB.byteString "],["
          <> intercalateB "," (map renderSimpleInputDrv (Map.toAscList drvInputDrvs))
          <> BB.byteString "],"
          <> rest
  where
    hasDynamic = any (not . Map.null . nodeChildren) (Map.elems drvInputDrvs)
    renderedOutputs = intercalateB "," (map renderOutput (Map.toAscList drvOutputs))
    rest =
      BB.char7 '['
        <> intercalateB "," (map (quote . encodeUtf8 . toS) (Set.toAscList drvInputSrcs))
        <> BB.byteString "],"
        <> quote drvPlatform
        <> BB.char7 ','
        <> quote drvBuilder
        <> BB.byteString ",["
        <> intercalateB "," (map quote drvArgs)
        <> BB.byteString "],["
        <> intercalateB "," (map renderEnv (Map.toAscList drvEnv))
        <> BB.byteString "])"
    renderSimpleInputDrv (p, node) =
      BB.char7 '('
        <> quote (encodeUtf8 (toS p))
        <> BB.byteString ",["
        <> intercalateB "," (map (quote . encodeUtf8 . renderOutputName) (Set.toAscList (nodeOutputs node)))
        <> BB.byteString "])"
    renderTreeInputDrv (p, node) =
      BB.char7 '(' <> quote (encodeUtf8 (toS p)) <> BB.char7 ',' <> renderInputNode node <> BB.char7 ')'
    renderInputNode InputDrvNode {nodeOutputs, nodeChildren} =
      BB.byteString "(["
        <> intercalateB "," (map (quote . encodeUtf8 . renderOutputName) (Set.toAscList nodeOutputs))
        <> BB.byteString "],["
        <> intercalateB
          ","
          ( map
              (\(o, ch) -> BB.char7 '(' <> quote (encodeUtf8 (renderOutputName o)) <> BB.char7 ',' <> renderInputNode ch <> BB.char7 ')')
              (Map.toAscList nodeChildren)
          )
        <> BB.byteString "])"
    renderOutput (outName, outSpec) =
      let (path, algo, hash) = case outSpec of
            DrvOutInputAddressed p -> (p, "", "")
            DrvOutCAFixed p a h -> (p, a, h)
            DrvOutCAFloating a -> ("", a, "")
            DrvOutDeferred -> ("", "", "")
       in BB.char7 '('
            <> quote (encodeUtf8 (renderOutputName outName))
            <> BB.char7 ','
            <> quote path
            <> BB.char7 ','
            <> quote algo
            <> BB.char7 ','
            <> quote hash
            <> BB.char7 ')'
    renderEnv (k, v) = BB.char7 '(' <> quote k <> BB.char7 ',' <> quote v <> BB.char7 ')'
    quote bs = BB.char7 '"' <> BS.foldr (\w acc -> escapeByte w <> acc) (BB.char7 '"') bs
    escapeByte w = case w of
      0x5c -> BB.byteString "\\\\" -- '\\'
      0x22 -> BB.byteString "\\\"" -- '"'
      0x0a -> BB.byteString "\\n" -- '\n'
      0x0d -> BB.byteString "\\r" -- '\r'
      0x09 -> BB.byteString "\\t" -- '\t'
      _ -> BB.word8 w
    intercalateB _ [] = mempty
    intercalateB sep (x : xs) = x <> foldMap (BB.byteString sep <>) xs

-- | Convenience wrapper returning UTF-8 'Text' (used in tests).
renderATermDrv :: ParsedDrv -> Text
renderATermDrv = decodeUtf8With lenientDecode . renderATermDrvBytes

-- | Output path name suffix used by Nix (@drvName@ for @out@, @drvName-output@ otherwise).
outputPathName :: Text -> OutputName -> Text
outputPathName drvName outName
  | renderOutputName outName == "out" = drvName
  | otherwise = drvName <> "-" <> renderOutputName outName

-- | Port of Nix @DownstreamPlaceholder::unknownCaOutput@.
downstreamPlaceholder :: DerivationBasename -> OutputName -> Text
downstreamPlaceholder drv outName =
  let drvNameNoExt =
        fromMaybe (renderStorePathName (basenameName (derivationBasename drv))) $
          T.stripSuffix ".drv" (renderStorePathName (basenameName (derivationBasename drv)))
      clearText =
        "nix-upstream-output:"
          <> renderStorePathHashPart (derivationBasenameHash drv)
          <> ":"
          <> outputPathName drvNameNoExt outName
      digest = BA.convert (Crypto.hash (encodeUtf8 clearText) :: Crypto.Digest Crypto.SHA256)
   in "/" <> Nix32.encode digest

-- | Port of Nix @DownstreamPlaceholder::unknownDerivation@ for dynamic derivations.
computedPlaceholder :: Text -> OutputName -> Text
computedPlaceholder basePlaceholder outName =
  let bare = fromMaybe basePlaceholder (T.stripPrefix "/" basePlaceholder)
      clearText = "nix-computed-output:" <> bare <> ":" <> renderOutputName outName
      digest = BA.convert (Crypto.hash (encodeUtf8 clearText) :: Crypto.Digest Crypto.SHA256)
   in "/" <> Nix32.encode digest

-- | Resolve a derivation in memory by substituting input placeholders with
-- concrete output store paths, computing deterministic output paths for any
-- deferred input-addressed outputs, and hashing the resulting ATerm with
-- @makeTextPath@.
resolveDerivationInMemory ::
  -- | Store directory, e.g. @"/nix/store"@.
  Text ->
  -- | Unresolved derivation basename (for the @.drv@ name).
  DerivationBasename ->
  -- | Parsed unresolved derivation.
  ParsedDrv ->
  -- | Placeholder string -> concrete store path (including storeDir).
  Map Text Text ->
  -- | Additional concrete input store paths (including storeDir).
  Set FilePath ->
  Either Text (DerivationBasename, Map OutputName Basename)
resolveDerivationInMemory storeDir drvBase parsed placeholders extraSrcs = do
  let drvFileName = renderStorePathName (basenameName (derivationBasename drvBase))
      drvNameNoExt = fromMaybe drvFileName (T.stripSuffix ".drv" drvFileName)
      bsReplacements = [(encodeUtf8 fromT, encodeUtf8 toT) | (fromT, toT) <- Map.toList placeholders]
      rewrite = applyByteReplacements bsReplacements
      baseResolved =
        parsed
          { drvInputDrvs = Map.empty,
            drvInputSrcs = drvInputSrcs parsed <> extraSrcs,
            drvBuilder = rewrite (drvBuilder parsed),
            drvArgs = map rewrite (drvArgs parsed),
            drvEnv = Map.map rewrite (drvEnv parsed)
          }
      deferredOutputs = Map.filter (== DrvOutDeferred) (drvOutputs baseResolved)
      (finalDrv, deterministicOuts) =
        if not (Map.null deferredOutputs)
          then
            let moduloHex = sha256Hex (renderATermDrvBytes baseResolved)
                computed =
                  Map.mapWithKey
                    ( \outName _ ->
                        let outSuffix = outputPathName drvNameNoExt outName
                            fp = "output:" <> renderOutputName outName <> ":sha256:" <> moduloHex <> ":" <> storeDir <> ":" <> outSuffix
                            hPart = storePathHashPartOf (encodeUtf8 fp)
                         in (hPart, outSuffix)
                    )
                    deferredOutputs
                -- Only rewrite outputs that were actually DrvOutDeferred.
                newOutputs =
                  Map.mapWithKey
                    ( \outName orig -> case Map.lookup outName computed of
                        Just (hPart, outSuffix) ->
                          DrvOutInputAddressed (encodeUtf8 (storeDir <> "/" <> renderStorePathHashPart hPart <> "-" <> outSuffix))
                        Nothing -> orig
                    )
                    (drvOutputs baseResolved)
                newEnv =
                  Map.union
                    ( Map.fromList
                        [ (encodeUtf8 (renderOutputName outName), encodeUtf8 (storeDir <> "/" <> renderStorePathHashPart hPart <> "-" <> outSuffix))
                        | (outName, (hPart, outSuffix)) <- Map.toList computed
                        ]
                    )
                    (drvEnv baseResolved)
                detBasenames =
                  Map.union
                    (Map.mapMaybe (\(hPart, outSuffix) -> makeBasename hPart <$> parseStorePathName outSuffix) computed)
                    (extractStaticOutputs (drvOutputs baseResolved))
             in (baseResolved {drvOutputs = newOutputs, drvEnv = newEnv}, detBasenames)
          else (baseResolved, extractStaticOutputs (drvOutputs baseResolved))
      resolvedATerm = renderATermDrvBytes finalDrv
      atermHex = sha256Hex resolvedATerm
      refs = map toS (Set.toAscList (drvInputSrcs finalDrv))
      textFp =
        "text:"
          <> T.concat [r <> ":" | r <- refs]
          <> "sha256:"
          <> atermHex
          <> ":"
          <> storeDir
          <> ":"
          <> drvFileName
      resolvedHash = storePathHashPartOf (encodeUtf8 textFp)
      resolvedBase =
        case parseStorePathName drvFileName >>= parseDerivationBasename . renderBasename . makeBasename resolvedHash of
          Just b -> Right b
          Nothing -> Left ("Failed to construct resolved derivation basename for " <> drvFileName)
  (,deterministicOuts) <$> resolvedBase

extractStaticOutputs :: Map OutputName DrvOutput -> Map OutputName Basename
extractStaticOutputs =
  Map.mapMaybe $ \case
    DrvOutInputAddressed fullPath | not (BS.null fullPath) -> parsePathBasename fullPath
    DrvOutCAFixed fullPath _ _ | not (BS.null fullPath) -> parsePathBasename fullPath
    _ -> Nothing
  where
    parsePathBasename bs = parseBasename (toS (takeFileName (toS (decodeUtf8With lenientDecode bs))))

applyByteReplacements :: [(ByteString, ByteString)] -> ByteString -> ByteString
applyByteReplacements pairs input =
  foldl' (\acc (fromB, toB) -> replaceBytes fromB toB acc) input pairs

replaceBytes :: ByteString -> ByteString -> ByteString -> ByteString
replaceBytes needle replacement haystack
  | BS.null needle = haystack
  | otherwise = BSL.toStrict . BB.toLazyByteString $ go haystack
  where
    go bs =
      let (before, match) = BS.breakSubstring needle bs
       in if BS.null match
            then BB.byteString before
            else BB.byteString before <> BB.byteString replacement <> go (BS.drop (BS.length needle) match)

sha256Hex :: ByteString -> Text
sha256Hex bs =
  let digest = Crypto.hash bs :: Crypto.Digest Crypto.SHA256
   in decodeUtf8With lenientDecode (convertToBase Base16 (BA.convert digest :: ByteString))
