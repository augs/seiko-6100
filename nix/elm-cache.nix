{ pkgs }:
let
  inherit (pkgs) lib;
  app = lib.importJSON ../elm.json;
  versions =
    app.dependencies.direct
    // app.dependencies.indirect
    // app.test-dependencies.direct
    // app.test-dependencies.indirect;
  hashes = {
    "elm/browser" = "sha256-wEn+dtuv+Vp0Olc8nr+dnCPRS6wxVDqAHvUuCAW3wyA=";
    "elm/bytes" = "sha256-ffzrWi2giPviA7VQxZvKKruB73dfb4MDETV9z4QMgVg=";
    "elm/core" = "sha256-dNcLuuyiHQFI5qKoYaxYxDX+t5Oj25J0IbjM5FBcfTw=";
    "elm/html" = "sha256-y0QQHmH4OtDieoP1mQaSNMyhU0tOMkLp89j3yMwqBNQ=";
    "elm/json" = "sha256-SG+ugH3aEQptpgFJ8VvYDFraOsD6kqvengydfFo8OFo=";
    "elm/random" = "sha256-abhT3YwVADBnkLrK057WcgCsOfZJXTOXir0M7fi0H3w=";
    "elm/svg" = "sha256-dGOQuIfUn3NEzHDe0WveUIdumKvjDx8uNUUmEe5gGsc=";
    "elm/time" = "sha256-NOTelLQwkzko/WsNoq1rvoEMHZd+NC8k+Mj9QOEWCnM=";
    "elm/url" = "sha256-+iGXYvO1LBuTAHg2pCtcJOR5aQoOgxKFtDLWfyKRUbg=";
    "elm/virtual-dom" = "sha256-pP8IpIp3g1XD25XOec8/vFlB+8nHWyVceccIzvQSlx4=";
    "elm-explorations/test" = "sha256-e+CUSpmJ6+exAMzCKVsKglMsPmhpbjoY6MHIZRfm/GU=";
  };
  # nixpkgs' registry predates several pins. Encode just the locked versions
  # in Elm's Data.Binary format (one version, no prior releases per package).
  byte =
    n:
    assert n >= 0 && n <= 255;
    "\\x${lib.fixedWidthString 2 "0" (lib.toHexString n)}";
  integer = n: "\\0\\0\\0\\0\\0\\0\\0${byte n}";
  sized = s: byte (builtins.stringLength s) + s;
  count = integer (builtins.length (builtins.attrNames versions));
  entry =
    name: version:
    lib.concatMapStrings sized (lib.splitString "/" name)
    + lib.concatMapStrings (n: byte (lib.toInt n)) (lib.splitString "." version)
    + integer 0;
  names = builtins.sort (a: b: builtins.lessThan (lib.splitString "/" a) (lib.splitString "/" b)) (
    builtins.attrNames versions
  );
  registry = count + count + lib.concatMapStrings (name: entry name versions.${name}) names;
  install =
    name: version:
    let
      parts = lib.splitString "/" name;
      src = pkgs.fetchFromGitHub {
        owner = builtins.head parts;
        repo = builtins.elemAt parts 1;
        rev = version;
        hash = hashes.${name};
      };
    in
    ''
      mkdir -p "$packages/${name}"
      cp -R ${src} "$packages/${name}/${version}"
    '';
in
pkgs.runCommand "seiko-7009-elm-packages" { } ''
  packages=$out/${app.elm-version}/packages
  ${lib.concatStringsSep "\n" (lib.mapAttrsToList install versions)}
  printf '%b' ${lib.escapeShellArg registry} > "$packages/registry.dat"
''
