{
  perSystem = { hsPkgs, lib, system, ... }:
    let
      kupo = hsPkgs.kupo;
    in
    {
      packages = {
        default = kupo.components.exes.kupo;
        kupo = kupo.components.exes.kupo;
        kupo-lib = kupo.components.library;
        kupo-tests = kupo.components.tests.unit;
        kupo-tests-accept = kupo.components.tests.accept;
        kupo-tests-devnet = kupo.components.tests.devnet;
      };

      checks = {
        kupo-unit = kupo.checks.unit;
      } // lib.optionalAttrs (system == "x86_64-linux") {
        # The devnet check runs on x86_64-linux only, like CI.
        kupo-devnet = kupo.checks.devnet;
      };
    };
}
