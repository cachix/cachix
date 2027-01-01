{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | The endpoint that publishes build traces to a binary cache.
--
-- A build trace records the result of a build: it maps an output of a derivation
-- (the key) to the store path that the build made (the value). Nix uses build
-- traces to find the outputs of content-addressed derivations.
--
-- A client sends this request body:
--
-- > {
-- >   "build_traces": [
-- >     {
-- >       "key": {"drv_basename": "<hash>-hello.drv", "output_name": "out"},
-- >       "value": {
-- >         "out_basename": "<hash>-hello",
-- >         "signatures": [{"key_name": "mycache.cachix.org-1", "sig": "<base64>"}]
-- >       }
-- >     }
-- >   ]
-- > }
--
-- The @data@ field of the response has one result for each key:
--
-- > {"results": [{"key": {"drv_basename": "<hash>-hello.drv", "output_name": "out"}, "outcome": "stored"}]}
--
-- The types 'PublishRequest', 'PublishResponse', and 'TraceResult' have the same
-- structure as this JSON. The types 'BuildTraceBatch' and 'BuildTraceResults'
-- hold the same data after validation. Use the validated types in clients and
-- handlers.
module Cachix.API.V3Alpha.BuildTraces
  ( -- * Routes
    PublishBuildTraces,
    MissingBuildTraces,

    -- * Wire types
    PublishRequest (..),
    PublishResponse (..),
    Trace (..),
    TraceKey (..),
    TraceValue (..),
    TraceSignature (..),
    DependencySource (..),
    OnConflict (..),
    defaultOnConflict,
    onConflictToOptional,
    dependencySourceOptions,
    DependencyTargets (..),
    dependencyTargetKeys,
    DependencyEntry (..),
    MissingTracesRequest (..),
    MissingTracesResponse (..),
    signaturesOf,
    TraceResult (..),
    TraceOutcome (..),
    renderTraceKey,

    -- * Request
    BuildTraceBatch,
    makeBuildTraceBatch,
    makeBuildTraceBatchWithDeps,
    makeBuildTraceBatchWithOptions,
    mergeBuildTracesWithDeps,
    buildTraceBatchOnConflict,
    ItemIndex (..),
    ItemCount (..),
    BatchError (..),
    renderBatchError,
    buildTraceBatchEntries,
    buildTraceBatchDependencies,
    maxBuildTracesPerBatch,
    maxSignaturesPerBuildTrace,
    maxDependencyEdgesPerBatch,

    -- * Missing request
    MissingTracesBatch,
    makeMissingTracesBatch,
    MissingBatchError (..),
    renderMissingBatchError,
    missingTracesBatchKeys,
    maxMissingKeysPerBatch,

    -- * Response
    BuildTraceResults,
    makeBuildTraceResults,
    toTraceResult,
    fromTraceResult,
    matchBuildTraceResults,
    ResultsMismatch (..),
    renderResultsMismatch,
    BuildTraceOutcome (..),
    isStored,

    -- * Codes
    module Cachix.API.V3Alpha.BuildTraces.Codes,
  )
where

import Cachix.API.V3.CacheName (CacheName)
import Cachix.API.V3.Json (Open (..), Wire (..), jsonOptions)
import Cachix.API.V3.Response
  ( Endpoint,
    OrUnknown,
    Unchecked,
  )
import Cachix.API.V3Alpha.BuildTraces.Codes
import Cachix.Nix.Signature (KeyName, SignatureBytes)
import Cachix.Nix.StorePath
  ( Basename,
    DerivationBasename,
    OutputName,
    StorePathHashPart,
    basenameHash,
    derivationBasenameHash,
    renderBasename,
    renderDerivationBasename,
    renderOutputName,
  )
import Cachix.Types.Session (Session)
import Data.Aeson
  ( FromJSON (..),
    Object,
    Options (..),
    SumEncoding (..),
    ToJSON (..),
    camelTo2,
    genericParseJSON,
    genericToJSON,
    object,
    withObject,
    (.:),
    (.:?),
    (.=),
  )
import Data.Aeson.Types (Parser)
import qualified Data.Graph as Graph
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Numeric.Natural (Natural)
import Protolude hiding (Location, from, trace)
import Servant.API (Capture, JSON, Lenient, ReqBody', Required, StdMethod (POST), (:>))
import Servant.Auth (Auth, BasicAuth, Cookie, JWT)
import qualified Prelude

-- * Routes

type BuildTraceAuth = Auth '[Cookie, JWT, BasicAuth] Session

-- | @POST \/cache\/{cache}\/build-traces@
type PublishBuildTraces =
  BuildTraceAuth
    :> "cache"
    :> Capture "cache" CacheName
    :> "build-traces"
    :> ReqBody' '[Required, Lenient] '[JSON] (Unchecked BuildTraceBatch)
    :> Endpoint 'POST 200 PublishWarning PublishNotFound PublishPrecondition BuildTraceResults

-- | @POST \/cache\/{cache}\/build-traces\/missing@
type MissingBuildTraces =
  BuildTraceAuth
    :> "cache"
    :> Capture "cache" CacheName
    :> "build-traces"
    :> "missing"
    :> ReqBody' '[Required, Lenient] '[JSON] (Unchecked MissingTracesBatch)
    :> Endpoint 'POST 200 Void PublishNotFound Void MissingTracesResponse

-- * Wire types

-- | The request body, before validation. See 'BuildTraceBatch'.
-- @build_traces@ and @dependencies@ are optional and default to empty.
-- @on_conflict@ defaults to @\"reject\"@.
data PublishRequest = PublishRequest
  { buildTraces :: Maybe [Trace],
    dependencies :: Maybe [DependencyEntry],
    onConflict :: Maybe OnConflict
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire PublishRequest

-- | What the server does when a build trace key already has a different output
-- path or derivation basename.
data OnConflict
  = -- | Reject the build trace and keep the stored mapping.
    Reject
  | -- | Replace the stored mapping and its outgoing dependency edges.
    Replace
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

onConflictOptions :: Options
onConflictOptions =
  jsonOptions
    { constructorTagModifier = \case
        "Reject" -> "reject"
        "Replace" -> "replace"
        other -> camelTo2 '_' other
    }

instance ToJSON OnConflict where
  toJSON = genericToJSON onConflictOptions

instance FromJSON OnConflict where
  parseJSON = genericParseJSON onConflictOptions

-- | The default conflict policy: reject the build trace and keep the stored
-- mapping. Encoded requests omit this value.
defaultOnConflict :: OnConflict
defaultOnConflict = Reject

-- | Encode an 'OnConflict' as an optional JSON field, omitting the default.
onConflictToOptional :: OnConflict -> Maybe OnConflict
onConflictToOptional = \case
  Reject -> Nothing
  Replace -> Just Replace

-- | The @data@ object of a publish response, before validation. See
-- 'BuildTraceResults'.
data PublishResponse = PublishResponse
  { results :: [TraceResult]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire PublishResponse

-- | The source node of a dependency entry.
--
-- Encodes as a tagged JSON object using @kind@:
--
-- * @{"kind": "trace", "drv_basename": "...", "output_name": "out"}@
-- * @{"kind": "output", "out_basename": "..."}@
data DependencySource
  = SourceTrace {drvBasename :: DerivationBasename, outputName :: OutputName}
  | SourceOutput {outBasename :: Basename}
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

dependencySourceOptions :: Options
dependencySourceOptions =
  jsonOptions
    { sumEncoding = TaggedObject "kind" "contents",
      constructorTagModifier = \case
        "SourceTrace" -> "trace"
        "SourceOutput" -> "output"
        other -> camelTo2 '_' other,
      allNullaryToStringTag = False,
      tagSingleConstructors = True
    }

instance ToJSON DependencySource where
  toJSON = genericToJSON dependencySourceOptions

instance FromJSON DependencySource where
  parseJSON = genericParseJSON dependencySourceOptions

-- | The direct dependency targets of a source node.
--
-- A missing @traces@ field and an empty list both decode to an empty list, so
-- encoders have one canonical representation: @{"traces": [...]}@.
newtype DependencyTargets = DependencyTargets {traces :: [TraceKey]}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

-- | The dependency target keys, with no missing/empty distinction.
dependencyTargetKeys :: DependencyTargets -> [TraceKey]
dependencyTargetKeys (DependencyTargets keys) = keys

instance ToJSON DependencyTargets where
  toJSON (DependencyTargets keys) = object ["traces" .= keys]

instance FromJSON DependencyTargets where
  parseJSON = withObject "DependencyTargets" $ \obj ->
    DependencyTargets . fromMaybe [] <$> obj .:? "traces"

-- | Direct 1-hop dependencies from a build trace or cached store output to
-- build traces.
data DependencyEntry = DependencyEntry
  { from :: DependencySource,
    dependsOn :: DependencyTargets
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire DependencyEntry

-- | Request body for @POST \/cache\/{cache}\/build-traces\/missing@.
data MissingTracesRequest = MissingTracesRequest
  { keys :: [TraceKey]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire MissingTracesRequest

-- | Response body for @POST \/cache\/{cache}\/build-traces\/missing@.
data MissingTracesResponse = MissingTracesResponse
  { missing :: [TraceKey]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire MissingTracesResponse

-- | One build trace in a request.
data Trace = Trace {key :: TraceKey, value :: TraceValue}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire Trace

-- | The output of a derivation that a build trace is about.
data TraceKey = TraceKey {drvBasename :: DerivationBasename, outputName :: OutputName}
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire TraceKey

-- | The store path of the output, with optional signatures.
--
-- @out_basename@ is required. @signatures@ defaults to an empty list when it is
-- absent from a request (managed caches sign entries automatically), but it is
-- always present in encoded values. Read the signatures with 'signaturesOf'.
data TraceValue = TraceValue {outBasename :: Basename, signatures :: [TraceSignature]}
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON) via Wire TraceValue

instance FromJSON TraceValue where
  parseJSON = withObject "TraceValue" $ \obj ->
    TraceValue <$> obj .: "out_basename" <*> (fromMaybe [] <$> obj .:? "signatures")

-- | A signature of a build trace, and the name of the key that made it. This is a
-- 'Signature' with field names in snake case.
data TraceSignature = TraceSignature {keyName :: KeyName, sig :: SignatureBytes}
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire TraceSignature

-- | What the server did with one build trace.
--
-- Only 'RejectedResult' carries errors, and it always carries at least one.
-- The wire format is @{"key": ..., "outcome": ...}@, plus @errors@ exactly for
-- rejected results. Decoding a combination that violates this rule is an error.
data TraceResult
  = StoredResult TraceKey
  | RejectedResult TraceKey (NonEmpty (OrUnknown BuildTraceError))
  | UnknownResult TraceKey Text
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

instance ToJSON TraceResult where
  toJSON = \case
    StoredResult key ->
      object
        [ "key" .= key,
          "outcome" .= (Recognized Stored :: Open TraceOutcome)
        ]
    RejectedResult key errors ->
      object
        [ "key" .= key,
          "outcome" .= (Recognized Rejected :: Open TraceOutcome),
          "errors" .= errors
        ]
    UnknownResult key name ->
      object
        [ "key" .= key,
          "outcome" .= (Unrecognized name :: Open TraceOutcome)
        ]

instance FromJSON TraceResult where
  parseJSON = withObject "TraceResult" parseTraceResult

parseTraceResult :: Object -> Parser TraceResult
parseTraceResult obj = do
  key <- obj .: "key"
  outcome <- obj .: "outcome"
  rawErrors <- obj .:? "errors" :: Parser (Maybe [OrUnknown BuildTraceError])
  case (outcome, rawErrors) of
    (Recognized Stored, Nothing) -> pure (StoredResult key)
    (Recognized Stored, Just _) -> Prelude.fail "A stored build trace must not have errors"
    (Recognized Rejected, Nothing) -> Prelude.fail "A rejected build trace must have errors"
    (Recognized Rejected, Just errors) ->
      case nonEmpty errors of
        Just found -> pure (RejectedResult key found)
        Nothing -> Prelude.fail "A rejected build trace must have at least one error"
    (Unrecognized name, Nothing) -> pure (UnknownResult key name)
    (Unrecognized _, Just _) -> Prelude.fail "An unknown build trace outcome must not have errors"

data TraceOutcome = Stored | Rejected
  deriving stock (Eq, Show, Enum, Bounded, Generic)
  deriving anyclass (NFData)
  deriving (ToJSON, FromJSON) via Wire TraceOutcome

-- | The key in the syntax that Nix uses for an output of a derivation:
-- @\<hash\>-hello.drv^out@.
renderTraceKey :: TraceKey -> Text
renderTraceKey TraceKey {drvBasename, outputName} = renderDerivationBasename drvBasename <> "^" <> renderOutputName outputName

renderDependencySource :: DependencySource -> Text
renderDependencySource = \case
  SourceTrace {drvBasename, outputName} -> renderTraceKey (TraceKey drvBasename outputName)
  SourceOutput {outBasename} -> renderBasename outBasename

-- | The signatures of a build trace.
signaturesOf :: TraceValue -> [TraceSignature]
signaturesOf TraceValue {signatures} = signatures

-- * Request

-- | The validated build traces and dependency edges of one request.
--
-- A batch has at most one output path for each key, at most
-- 'maxBuildTracesPerBatch' build traces, at most 'maxSignaturesPerBuildTrace'
-- signatures for each build trace, no self-loops, and no intra-batch cycles.
-- The constructor is not exported. Use 'makeBuildTraceBatch',
-- 'makeBuildTraceBatchWithDeps', or 'makeBuildTraceBatchWithOptions'.
data BuildTraceBatch = BuildTraceBatch
  { batchTraces :: Map TraceKey TraceValue,
    batchDependencies :: Map DependencySource (Set TraceKey),
    batchOnConflict :: OnConflict
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

maxBuildTracesPerBatch, maxSignaturesPerBuildTrace, maxDependencyEdgesPerBatch, maxMissingKeysPerBatch :: Natural
maxBuildTracesPerBatch = 256
maxSignaturesPerBuildTrace = 16
maxDependencyEdgesPerBatch = 4096
maxMissingKeysPerBatch = 2048

-- | A zero-based position in an input list.
newtype ItemIndex = ItemIndex Natural
  deriving stock (Eq, Ord, Show)
  deriving newtype (Num, Enum, NFData)

-- | A number of items in an input list.
newtype ItemCount = ItemCount Natural
  deriving stock (Eq, Ord, Show)
  deriving newtype (Num, Enum, NFData)

-- | Why a publish request is not a valid batch.
data BatchError
  = -- | Two build traces have the same key but different output paths.
    ConflictingOutputs
      { errorKey :: TraceKey,
        firstIndex :: ItemIndex,
        laterIndex :: ItemIndex
      }
  | -- | Two build traces have the same derivation hash and output name, but
    -- different derivation basenames.
    ConflictingDerivationPath
      { errorKey :: TraceKey,
        firstIndex :: ItemIndex,
        laterIndex :: ItemIndex
      }
  | -- | The number of different keys.
    TooManyTraces {traceCount :: ItemCount}
  | -- | The key, the position of its first build trace, and the number of different
    -- signatures.
    TooManySignatures
      { errorKey :: TraceKey,
        traceIndex :: ItemIndex,
        signatureCount :: ItemCount
      }
  | -- | Total distinct dependency edges exceed 'maxDependencyEdgesPerBatch'.
    TooManyDependencies {dependencyCount :: ItemCount}
  | -- | A dependency entry lists its own source node as a target.
    SelfDependency
      { sourceKey :: DependencySource,
        entryIndex :: ItemIndex,
        targetIndex :: ItemIndex
      }
  | -- | The @dependencies@ in this batch contain a cycle.
    DependencyCycle {cycleKeys :: NonEmpty TraceKey}
  deriving stock (Eq, Show)

data NodeHashKey
  = HashTrace
      { traceHash :: StorePathHashPart,
        traceOutput :: OutputName
      }
  | HashOutput {outputHash :: StorePathHashPart}
  deriving stock (Eq, Ord)

-- | Merge the build traces that have the same key and output path and validate
-- dependencies. 'Left' has all errors; on 'Right' the batch is valid and can be
-- used to create a 'BuildTraceBatch'.
validateBuildTracesWithDeps :: [Trace] -> [DependencyEntry] -> Either (NonEmpty BatchError) (Map TraceKey TraceValue, Map DependencySource (Set TraceKey))
validateBuildTracesWithDeps traces deps =
  case nonEmpty allErrors of
    Just errors -> Left errors
    Nothing -> Right (tracesMap, depMap)
  where
    traceHashKey :: TraceKey -> (StorePathHashPart, OutputName)
    traceHashKey TraceKey {drvBasename, outputName} = (derivationBasenameHash drvBasename, outputName)

    hashTraceKey :: DerivationBasename -> OutputName -> NodeHashKey
    hashTraceKey drvBasename outputName =
      HashTrace
        { traceHash = derivationBasenameHash drvBasename,
          traceOutput = outputName
        }

    hashOutputKey :: Basename -> NodeHashKey
    hashOutputKey outBasename = HashOutput {outputHash = basenameHash outBasename}

    sourceHashKey :: DependencySource -> NodeHashKey
    sourceHashKey = \case
      SourceTrace {drvBasename, outputName} -> hashTraceKey drvBasename outputName
      SourceOutput {outBasename} -> hashOutputKey outBasename

    targetHashKey :: TraceKey -> NodeHashKey
    targetHashKey TraceKey {drvBasename, outputName} = hashTraceKey drvBasename outputName

    sourceAsTarget :: DependencySource -> Maybe TraceKey
    sourceAsTarget = \case
      SourceTrace {drvBasename, outputName} -> Just (TraceKey drvBasename outputName)
      SourceOutput {} -> Nothing

    -- Keyed by (drv_hash, output_name) to match the database unique constraint.
    (conflicts, entries) = foldl' insert ([], Map.empty) (zip [0 ..] traces)
    insert (found, merged) (position, Trace {key, value = new}) =
      let hk = traceHashKey key
       in case Map.lookup hk merged of
            Just (first', existingKey, old@TraceValue {outBasename})
              | existingKey /= key ->
                  (found <> [ConflictingDerivationPath key first' position], merged)
              | outBasename /= newOutBasename ->
                  (found <> [ConflictingOutputs key first' position], merged)
              | otherwise ->
                  ( found,
                    Map.insert
                      hk
                      (first', existingKey, TraceValue {outBasename, signatures = distinct (signaturesOf old <> signaturesOf new)})
                      merged
                  )
            Nothing ->
              ( found,
                Map.insert hk (position, key, TraceValue {outBasename = newOutBasename, signatures = distinct (signaturesOf new)}) merged
              )
      where
        TraceValue {outBasename = newOutBasename} = new
    distinct = Set.toAscList . Set.fromList
    sizeErrors = [TooManyTraces (ItemCount (count entries)) | count entries > maxBuildTracesPerBatch]
    signatureErrors =
      map snd . sortOn fst $
        [ (position, TooManySignatures key position (ItemCount (count (signaturesOf value))))
        | (position, key, value) <- Map.elems entries,
          count (signaturesOf value) > maxSignaturesPerBuildTrace
        ]

    selfLoopErrors =
      concat
        [ case from of
            SourceTrace {} ->
              [ SelfDependency from entryIdx depIdx
              | (depIdx, child) <- zip [0 ..] (dependencyTargetKeys dependsOn),
                sourceHashKey from == targetHashKey child
              ]
            SourceOutput {} -> []
        | (entryIdx, DependencyEntry {from, dependsOn}) <- zip [0 ..] deps
        ]

    -- Group dependencies by full DependencySource and full TraceKey so
    -- differing derivation basenames with the same hash are preserved for
    -- server-side derivation conflict checks, while self-loop and cycle
    -- detection still operate on canonical NodeHashKeys.
    depMap :: Map DependencySource (Set TraceKey)
    depMap =
      Map.filter (not . Set.null) $
        foldl' addGroup Map.empty deps
      where
        addGroup acc DependencyEntry {from, dependsOn} =
          let pHash = sourceHashKey from
              targets = Set.fromList [t | t <- dependencyTargetKeys dependsOn, targetHashKey t /= pHash]
           in Map.insertWith Set.union from targets acc

    cycleGraph :: Map NodeHashKey (TraceKey, Set NodeHashKey)
    cycleGraph =
      foldl' addCycleEdges Map.empty (Map.toList depMap)
      where
        addCycleEdges acc (source, targets) =
          case sourceAsTarget source of
            Nothing -> acc
            Just srcKey ->
              let hk = sourceHashKey source
                  targetHashes = Set.map targetHashKey targets
               in Map.insertWith (\(kOld, sOld) (_, sNew) -> (kOld, Set.union sOld sNew)) hk (srcKey, targetHashes) acc

    depEdgeCount = foldl' (\acc s -> acc + count s) 0 depMap
    depSizeErrors = [TooManyDependencies (ItemCount depEdgeCount) | depEdgeCount > maxDependencyEdgesPerBatch]

    cycleErrors =
      [ DependencyCycle cycleKeys
      | Graph.CyclicSCC nodes <-
          Graph.stronglyConnComp
            [ (srcKey, hk, Set.toList targetHashes)
            | (hk, (srcKey, targetHashes)) <- Map.toList cycleGraph
            ],
        Just cycleKeys <- [nonEmpty nodes]
      ]

    allErrors = conflicts <> sizeErrors <> signatureErrors <> selfLoopErrors <> depSizeErrors <> cycleErrors

    tracesMap = Map.fromList [(k, v) | (_, k, v) <- Map.elems entries]

-- | Merge the build traces that have the same key and output path, validate
-- dependencies, and find all errors. If there are errors, no batch is
-- returned.
mergeBuildTracesWithDeps :: OnConflict -> [Trace] -> [DependencyEntry] -> Either (NonEmpty BatchError) BuildTraceBatch
mergeBuildTracesWithDeps onConflict traces deps = do
  (batchTraces, batchDependencies) <- validateBuildTracesWithDeps traces deps
  pure BuildTraceBatch {batchTraces, batchDependencies, batchOnConflict = onConflict}

-- | 'length' as a 'Natural'.
count :: (Foldable f) => f a -> Natural
count = foldl' (\total _ -> total + 1) 0

-- | Make a batch to send to the server. Build traces with the same key and output
-- path become one build trace with all their signatures. 'Left' has all errors.
makeBuildTraceBatch :: [Trace] -> Either (NonEmpty BatchError) BuildTraceBatch
makeBuildTraceBatch traces = makeBuildTraceBatchWithDeps traces []

-- | Make a batch with build traces and dependency edges.
makeBuildTraceBatchWithDeps :: [Trace] -> [DependencyEntry] -> Either (NonEmpty BatchError) BuildTraceBatch
makeBuildTraceBatchWithDeps = makeBuildTraceBatchWithOptions Reject

-- | Make a batch with build traces, dependency edges, and a conflict policy.
makeBuildTraceBatchWithOptions :: OnConflict -> [Trace] -> [DependencyEntry] -> Either (NonEmpty BatchError) BuildTraceBatch
makeBuildTraceBatchWithOptions = mergeBuildTracesWithDeps

-- | The conflict policy of the batch.
buildTraceBatchOnConflict :: BuildTraceBatch -> OnConflict
buildTraceBatchOnConflict BuildTraceBatch {batchOnConflict} = batchOnConflict

renderBatchError :: BatchError -> Text
renderBatchError = \case
  ConflictingOutputs key _ _ -> "Build trace " <> renderTraceKey key <> " has two different output paths in the request"
  ConflictingDerivationPath key _ _ -> "Build trace " <> renderTraceKey key <> " has a different derivation basename than another build trace with the same derivation hash in the request"
  TooManyTraces _ -> "Too many build traces: a request can have at most " <> show maxBuildTracesPerBatch
  TooManySignatures key _ _ -> "Too many signatures for build trace " <> renderTraceKey key <> ": a build trace can have at most " <> show maxSignaturesPerBuildTrace
  TooManyDependencies _ -> "Too many dependency edges: a request can have at most " <> show maxDependencyEdgesPerBatch
  SelfDependency src _ _ -> "Dependency source " <> renderDependencySource src <> " cannot depend on itself"
  DependencyCycle nodes -> "Build trace dependencies contain a cycle involving " <> Text.intercalate ", " (map renderTraceKey (toList nodes))

-- | The build traces in the batch, sorted by key.
buildTraceBatchEntries :: BuildTraceBatch -> [Trace]
buildTraceBatchEntries BuildTraceBatch {batchTraces} = uncurry Trace <$> Map.toAscList batchTraces

-- | The deduplicated 1-hop dependency entries in the batch.
buildTraceBatchDependencies :: BuildTraceBatch -> [DependencyEntry]
buildTraceBatchDependencies BuildTraceBatch {batchDependencies} =
  [ DependencyEntry
      { from = parent,
        dependsOn = DependencyTargets (Set.toAscList children)
      }
  | (parent, children) <- Map.toAscList batchDependencies
  ]

instance ToJSON BuildTraceBatch where
  toJSON batch@BuildTraceBatch {batchOnConflict} =
    let entries = buildTraceBatchEntries batch
        deps = buildTraceBatchDependencies batch
     in toJSON
          PublishRequest
            { buildTraces = case (entries, deps) of
                ([], _ : _) -> Nothing
                _ -> Just entries,
              dependencies = case deps of
                [] -> Nothing
                xs -> Just xs,
              onConflict = onConflictToOptional batchOnConflict
            }

-- * Missing request

-- | Validated list of trace keys for @POST \/cache\/{cache}\/build-traces\/missing@.
newtype MissingTracesBatch = MissingTracesBatch [TraceKey]
  deriving stock (Eq, Show)
  deriving newtype (NFData)

data MissingBatchError
  = TooManyMissingKeys {missingKeyCount :: ItemCount}
  deriving stock (Eq, Show)

makeMissingTracesBatch :: [TraceKey] -> Either (NonEmpty MissingBatchError) MissingTracesBatch
makeMissingTracesBatch ks
  | uniqueCount > maxMissingKeysPerBatch = Left (TooManyMissingKeys (ItemCount uniqueCount) :| [])
  | otherwise = Right (MissingTracesBatch uniqueKeys)
  where
    uniqueKeys = Set.toAscList (Set.fromList ks)
    uniqueCount = count uniqueKeys

renderMissingBatchError :: MissingBatchError -> Text
renderMissingBatchError = \case
  TooManyMissingKeys _ -> "Too many build trace keys: a request can have at most " <> show maxMissingKeysPerBatch

missingTracesBatchKeys :: MissingTracesBatch -> [TraceKey]
missingTracesBatchKeys (MissingTracesBatch ks) = ks

instance ToJSON MissingTracesBatch where
  toJSON = toJSON . MissingTracesRequest . missingTracesBatchKeys

-- * Response

-- | What the server did with one build trace.
data BuildTraceOutcome
  = -- | The cache has the build trace.
    OutcomeStored
  | -- | The server did not store the build trace, for these reasons.
    OutcomeRejected (NonEmpty (OrUnknown BuildTraceError))
  | -- | A newer server sent an outcome that this version does not have. The field
    -- is its name. Do not assume that the cache has the build trace.
    OutcomeUnknown Text
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

-- | Whether the cache has the build trace. 'False' for an unknown outcome.
isStored :: BuildTraceOutcome -> Bool
isStored = \case
  OutcomeStored -> True
  OutcomeRejected _ -> False
  OutcomeUnknown _ -> False

-- | The outcome of each build trace in a batch.
--
-- The server must build the results with 'makeBuildTraceResults'.
--
-- The client must read the results with 'matchBuildTraceResults'.
newtype BuildTraceResults = BuildTraceResults (Map TraceKey BuildTraceOutcome)
  deriving stock (Eq, Show)
  deriving newtype (NFData)

-- | Make the response for a batch. Calls the function once for each key in the batch.
makeBuildTraceResults :: (Applicative f) => (TraceKey -> f BuildTraceOutcome) -> BuildTraceBatch -> f BuildTraceResults
makeBuildTraceResults outcome BuildTraceBatch {batchTraces} =
  BuildTraceResults <$> Map.traverseWithKey (\key _ -> outcome key) batchTraces

-- | Why the results of a response do not match the batch of the request.
data ResultsMismatch
  = -- | The batch has the key, but the response has no result for it.
    MissingResult TraceKey
  | -- | The response has a result for a key that is not in the batch.
    UnexpectedResult TraceKey
  deriving stock (Eq, Show)

-- | Get the outcomes from a response to the given batch. 'Left' has all mismatches.
matchBuildTraceResults :: BuildTraceBatch -> BuildTraceResults -> Either (NonEmpty ResultsMismatch) (Map TraceKey BuildTraceOutcome)
matchBuildTraceResults BuildTraceBatch {batchTraces} (BuildTraceResults results) =
  maybe (Right results) Left . nonEmpty $
    map MissingResult (Map.keys (Map.difference batchTraces results))
      <> map UnexpectedResult (Map.keys (Map.difference results batchTraces))

renderResultsMismatch :: ResultsMismatch -> Text
renderResultsMismatch = \case
  MissingResult key -> "The response has no result for build trace " <> renderTraceKey key
  UnexpectedResult key -> "The response has a result for build trace " <> renderTraceKey key <> ", which was not in the request"

toTraceResult :: TraceKey -> BuildTraceOutcome -> TraceResult
toTraceResult key = \case
  OutcomeStored -> StoredResult key
  OutcomeRejected found -> RejectedResult key found
  OutcomeUnknown name -> UnknownResult key name

-- | Convert a wire result without any possibility of failure.
fromTraceResult :: TraceResult -> (TraceKey, BuildTraceOutcome)
fromTraceResult = \case
  StoredResult key -> (key, OutcomeStored)
  RejectedResult key errors -> (key, OutcomeRejected errors)
  UnknownResult key name -> (key, OutcomeUnknown name)

-- | Encodes as @{"results": [...]}@.
instance ToJSON BuildTraceResults where
  toJSON (BuildTraceResults results) =
    toJSON PublishResponse {results = uncurry toTraceResult <$> Map.toAscList results}

-- | Fails if a key has two results.
instance FromJSON BuildTraceResults where
  parseJSON found = do
    PublishResponse {results = rawResults} <- parseJSON found
    let results = map fromTraceResult rawResults
        byKey = Map.fromList results
    when (Map.size byKey /= length results) $
      Prelude.fail "The response has more than one result for the same build trace key"
    pure (BuildTraceResults byKey)
