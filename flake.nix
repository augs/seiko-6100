{
  description = "A working Seiko 7009 mechanical watch in Elm and CAD";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { self, nixpkgs }:
    let
      inherit (nixpkgs) lib;
      systems = [
        "aarch64-darwin"
        "x86_64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];
      forEachSystem =
        f:
        lib.genAttrs systems (
          system:
          let
            pkgs = nixpkgs.legacyPackages.${system};
            elmCache = import ./nix/elm-cache.nix { inherit pkgs; };
            nodejs = pkgs.nodejs_22;
            tools = with pkgs.elmPackages; [
              elm
              elm-test
              elm-format
            ];
            seed = ''
              mkdir -p "$ELM_HOME"
              cp -R ${elmCache}/. "$ELM_HOME/"
              chmod -R u+w "$ELM_HOME"
            '';
            mkVerifyApp =
              name: args:
              let
                script = pkgs.writeShellScriptBin name ''
                  set -euo pipefail
                  export PATH="${lib.makeBinPath (tools ++ [ nodejs ])}:$PATH"
                  export ELM_HOME="$PWD/elm-stuff/nix-${builtins.baseNameOf elmCache}"
                  if [ ! -f "$ELM_HOME/.seeded" ]; then
                    ${seed}
                    touch "$ELM_HOME/.seeded"
                  fi
                  exec node cad/verify.mjs ${args} "$@"
                '';
              in
              {
                type = "app";
                program = "${script}/bin/${name}";
              };
          in
          f {
            inherit
              pkgs
              system
              nodejs
              tools
              seed
              elmCache
              mkVerifyApp
              ;
          }
        );
    in
    {
      packages = forEachSystem (
        {
          pkgs,
          nodejs,
          tools,
          seed,
          ...
        }:
        {
          default = pkgs.buildNpmPackage {
            pname = "seiko-7009";
            version = (lib.importJSON ./package.json).version;
            inherit nodejs;
            src = lib.fileset.toSource {
              root = ./.;
              fileset = lib.fileset.unions [
                ./elm.json
                ./index.html
                ./LICENSE
                ./CREDITS.md
                ./package.json
                ./package-lock.json
                ./cad
                ./src
                ./tests
                ./scripts
                ./public/7009A.pdf
                ./public/cad-nominal.json
                ./public/cad-nominal.bin
                ./public/mark.svg
                ./public/overlays
              ];
            };
            npmDepsHash = "sha256-7C4Q57Qx0uiW6wbAuKHFKvT6s1LEztVqoXsC4S/hpfY=";
            nativeBuildInputs = tools;
            preBuild = ''
              export ELM_HOME="$TMPDIR/elm-home"
              ${seed}
            '';
            doCheck = true;
            checkPhase = ''
              runHook preCheck
              elm-format --validate src tests
              npm run format:check
              npm test
              npm run check:cad-sync -- --dist
              runHook postCheck
            '';
            installPhase = ''
              runHook preInstall
              cp -R dist "$out"
              runHook postInstall
            '';
          };
        }
      );
      apps = forEachSystem (
        { mkVerifyApp, ... }:
        {
          verify-assembly = mkVerifyApp "verify-assembly" "--assembly";
          verify-escapement = mkVerifyApp "verify-escapement" "--escapement";
          export-step = mkVerifyApp "export-step" "--step dist/seiko-7009a-caliber.step --report dist/verification-report.json";
        }
      );
      checks = forEachSystem ({ system, ... }: { inherit (self.packages.${system}) default; });
      devShells = forEachSystem (
        {
          pkgs,
          nodejs,
          tools,
          elmCache,
          seed,
          ...
        }:
        {
          default = pkgs.mkShell {
            packages = tools ++ [
              nodejs
              pkgs.nixfmt
              pkgs.prefetch-npm-deps
            ];
            shellHook = ''
              export ELM_HOME="$PWD/elm-stuff/nix-${builtins.baseNameOf elmCache}"
              if [ ! -f "$ELM_HOME/.seeded" ]; then
                ${seed}
                touch "$ELM_HOME/.seeded"
              fi
            '';
          };
        }
      );
      formatter = forEachSystem ({ pkgs, ... }: pkgs.nixfmt);
    };
}
