module Cachix.Client.Exception (CachixException (..)) where

import Protolude

data CachixException
  = UnsupportedNixVersion Text
  | UserEnvNotSet Text
  | MustBeRoot Text
  | NixOSInstructions Text
  | AmbiguousInput Text
  | NoSigningKey Text
  | NoInput Text
  | NoConfig Text
  | NetRcParseError Text
  | IncludeNotFound Text
  | CircularInclude Text
  | NarStreamingError ExitCode Text
  | NarHashMismatch Text
  | DeprecatedCommand Text
  | ArtifactNotFound Text
  | PinNotFound Text
  | AccessDeniedBinaryCache Text
  | BinaryCacheNotFound Text
  | ImportUnsupportedHash Text
  | RemoveCacheUnsupported Text
  | InvalidStorePath Text
  | NixConfParseError Text
  | NixConfReadFailed Text
  | NixConfWriteFailed Text
  | SecretSpecError Text
  deriving (Show, Typeable)

instance Exception CachixException where
  displayException (UnsupportedNixVersion s) = toS s
  displayException (UserEnvNotSet s) = toS s
  displayException (MustBeRoot s) = toS s
  displayException (NixOSInstructions s) = toS s
  displayException (AmbiguousInput s) = toS s
  displayException (NoInput s) = toS s
  displayException (NoConfig s) = toS s
  displayException (ArtifactNotFound s) = toS s
  displayException (PinNotFound s) = toS s
  displayException (NoSigningKey s) = toS s
  displayException (NetRcParseError s) = toS s
  displayException (IncludeNotFound s) = toS s
  displayException (CircularInclude s) = toS s
  displayException (NarStreamingError _ s) = toS s
  displayException (NarHashMismatch s) = toS s
  displayException (DeprecatedCommand s) = toS s
  displayException (AccessDeniedBinaryCache s) = toS s
  displayException (BinaryCacheNotFound s) = toS s
  displayException (ImportUnsupportedHash s) = toS s
  displayException (RemoveCacheUnsupported s) = toS s
  displayException (InvalidStorePath s) = toS s
  displayException (NixConfParseError s) = toS s
  displayException (NixConfReadFailed s) = toS s
  displayException (NixConfWriteFailed s) = toS s
  displayException (SecretSpecError s) = toS s
