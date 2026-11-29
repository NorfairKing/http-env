{ mkDerivation, autodocodec, base, bytestring, containers, deepseq
, hashable, http-client, http-client-tls, http-types, lib
, monad-logger, network-uri, opt-env-conf, pretty-show, prometheus
, retry, scientific, servant-client, servant-client-core
, stm-containers, text, time, token-limiter-concurrent, unliftio
, validity, validity-containers, validity-time
}:
mkDerivation {
  pname = "http-env";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    autodocodec base bytestring containers deepseq hashable http-client
    http-client-tls http-types monad-logger network-uri opt-env-conf
    pretty-show prometheus retry scientific servant-client
    servant-client-core stm-containers text time
    token-limiter-concurrent unliftio validity validity-containers
    validity-time
  ];
  homepage = "https://github.com/NorfairKing/http-env#readme";
  description = "Outbound HTTP to one dependency at a time, with retries, a circuit breaker and a failure budget";
  license = lib.licenses.unfree;
  hydraPlatforms = lib.platforms.none;
}
