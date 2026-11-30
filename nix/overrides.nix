{ lib
, haskell
, ...
}:

self: _:
with lib;
with haskell.lib;

let
  # A default build, made strict: built from an sdist, so a file the cabal
  # file forgot to list fails here rather than on Hackage, and with warnings
  # as errors, which stays out of the cabal files so that a warning a later
  # GHC invents fails this build and not the build of whoever depends on this.
  httpEnvPkg = name: buildStrictly (self.callPackage (../${name}) { });

  httpEnvPackages = {
    http-env = httpEnvPkg "http-env";
    # The generators and the test suite live here, so this is the package
    # whose checks run.
    http-env-gen = httpEnvPkg "http-env-gen";
  };
in
{
  inherit httpEnvPackages;
}
  // httpEnvPackages
