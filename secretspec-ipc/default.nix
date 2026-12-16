{ mkDerivation, aeson, attoparsec, attoparsec-aeson, base
, bytestring, filepath, hspec, lib, process, text, time, unix
}:
mkDerivation {
  pname = "secretspec-ipc";
  version = "0.1.0.0";
  src = ./.;
  libraryHaskellDepends = [
    aeson attoparsec attoparsec-aeson base bytestring filepath process
    text time unix
  ];
  testHaskellDepends = [ aeson base bytestring hspec text ];
  homepage = "https://github.com/cachix/cachix/tree/master/secretspec-ipc";
  description = "Haskell client for the SecretSpec resolver protocol";
  license = lib.meta.getLicenseFromSpdxId "Apache-2.0";
}
