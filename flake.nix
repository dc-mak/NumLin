{
  description = "NumLin: Linear Types for Linear Algebra";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/b1b875982b17dabde9b4a37f3e229e74913e6db3";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        op = pkgs.ocamlPackages;
        pkg = op.buildDunePackage {
          pname = "numlin";
          version = "0.1.0";
          src = ./.;
          nativeBuildInputs = [ op.menhir ];
          propagatedBuildInputs = [
            op.base
            op.ctypes
            op.owl
            op.menhirLib
            op.sexplib0
            op.stdio
            op.ppx_jane
            op.lwt
            op.lwt_ppx
            op.lambda-term
            op.core
            op.core_bench
          ];
          buildPhase = ''
            runHook preBuild
            dune build bin/repl.exe bin/transpile.exe --display=short
            runHook postBuild
          '';
          installPhase = ''
            runHook preInstall
            mkdir -p $out/bin
            cp _build/default/bin/repl.exe $out/bin/numlin-repl
            cp _build/default/bin/transpile.exe $out/bin/numlin-transpile
            runHook postInstall
          '';
        };
      in
      {
        packages.default = pkg;
        devShells.default = pkgs.mkShell {
          inputsFrom = [ pkg ];
        };
      }
    );
}
