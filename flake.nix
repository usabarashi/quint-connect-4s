{
  description = "quint-connect-4s: model-based testing that connects Quint specifications with Scala implementations";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs =
    { nixpkgs, ... }:
    let
      # nixpkgs-unstable (26.11) has dropped x86_64-darwin. Intel macOS needs both a
      # "github:NixOS/nixpkgs/nixos-26.05" input and "x86_64-darwin" re-added here.
      systems = [
        "aarch64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          packages = with pkgs; [
            jdk21
            # nixpkgs ships sbt 2.x, while `project/build.properties` pins 1.10.7.
            sbt
            scala-cli
            # Ships the Quint CLI together with the Rust evaluator and Apalache,
            # so `quint run --mbt` works without downloading them at runtime.
            quint
            # Only needed if you want a different Quint than the one nixpkgs pins:
            #   npm install -g @informalsystems/quint@0.35.0
            nodejs_22
          ];

          JAVA_HOME = "${pkgs.jdk21}";

          shellHook = ''
            echo "quint-connect-4s dev shell — $(quint --version 2>/dev/null | head -n1)"
            echo "  sbt test          unit tests + the tictactoe model-based test"
            echo "  scala-cli test .  the same without sbt"
            echo "  MBT_VERBOSE=1     print the traces and steps while replaying"
            echo "  QUINT_SEED=<n>    reproduce a failure reported by the runner"
          '';
        };
      });

      formatter = forAllSystems (pkgs: pkgs.nixfmt);
    };
}
