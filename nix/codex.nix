{ pkgs }:
let
  version = "0.177.3";
  system = pkgs.stdenv.hostPlatform.system;
  hashes = {
    x86_64-linux = "sha256-vZg/KgUlzvc2KH6G7Mx0G1GGclLuqJHswpZ61sg+GRo=";
    aarch64-linux = "sha256-iNtZaVyM+WN66ayZeOA32WnRHB2GL34mhHr0SAN0YIA=";
  };
  binary = "codex-${pkgs.stdenv.hostPlatform.parsed.cpu.name}-unknown-linux-musl";
in
if !(hashes ? ${system}) || pkgs.lib.versionAtLeast pkgs.codex.version version then
  pkgs.codex
else
  pkgs.stdenvNoCC.mkDerivation {
    pname = "codex";
    inherit version;
    src = pkgs.fetchurl {
      url = "https://github.com/openai/codex/releases/download/rust-v${version}/${binary}.tar.gz";
      hash = hashes.${system};
    };
    sourceRoot = ".";
    dontStrip = true;
    installPhase = ''
      install -Dm755 ${binary} "$out/bin/codex"
    '';
    meta.mainProgram = "codex";
  }
