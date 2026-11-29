{ mkDerivation, aeson, autodocodec, base, bytestring, containers
, genvalidity, genvalidity-containers, genvalidity-sydtest
, genvalidity-time, http-client, http-client-tls, http-env
, http-types, lib, monad-logger, opt-env-conf, opt-env-conf-test
, prometheus, QuickCheck, retry, servant, servant-client
, servant-client-core, streaming-commons, sydtest, sydtest-discover
, text, time, token-limiter-concurrent, unliftio, wai, warp
}:
mkDerivation {
  pname = "http-env-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base containers genvalidity genvalidity-containers genvalidity-time
    http-env QuickCheck time
  ];
  testHaskellDepends = [
    aeson autodocodec base bytestring containers genvalidity-sydtest
    genvalidity-time http-client http-client-tls http-env http-types
    monad-logger opt-env-conf opt-env-conf-test prometheus QuickCheck
    retry servant servant-client servant-client-core streaming-commons
    sydtest text time token-limiter-concurrent unliftio wai warp
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/http-env#readme";
  description = "Generators and tests for http-env";
  license = lib.licenses.unfree;
  hydraPlatforms = lib.platforms.none;
}
