{ pkgs }:
let
  version = "0.178.0";
  system = pkgs.stdenv.hostPlatform.system;
  hashes = {
    x86_64-linux = {
      codex = "sha256-BQljD9KmXG3Zazu2/dfjkix4iZsyS+hnSPb8NTW4cF8=";
      codeModeHost = "sha256-ZmhcNed3uwGUWHld8KGsSGXdPj58SJ/HA9RcIZgQgRI=";
    };
    aarch64-linux = {
      codex = "sha256-uxLCtwz73d+aMCZ5mYCgJlfpG/KVqUoUkLVPdguGneo=";
      codeModeHost = "sha256-RNCU1Fotc2Bf9/zibGe2s4SZGUp1hePuutwvL9JuFRg=";
    };
  };
  cpu = pkgs.stdenv.hostPlatform.parsed.cpu.name;
  binary = "codex-${cpu}-unknown-linux-musl";
  codeModeHostBinary = "codex-code-mode-host-${cpu}-unknown-linux-musl";
  releaseUrl =
    name:
    "https://github.com/openai/codex/releases/download/rust-v${version}/${name}.tar.gz";
in
if !(hashes ? ${system}) || pkgs.lib.versionAtLeast pkgs.codex.version version then
  pkgs.codex
else
  let
    codexSrc = pkgs.fetchurl {
      url = releaseUrl binary;
      hash = hashes.${system}.codex;
    };
    codeModeHostSrc = pkgs.fetchurl {
      url = releaseUrl codeModeHostBinary;
      hash = hashes.${system}.codeModeHost;
    };
  in
  pkgs.stdenvNoCC.mkDerivation {
    pname = "codex";
    inherit version;
    dontUnpack = true;
    dontStrip = true;
    installPhase = ''
      tar -xzf ${codexSrc}
      tar -xzf ${codeModeHostSrc}
      install -Dm755 ${binary} "$out/bin/codex"
      install -Dm755 ${codeModeHostBinary} "$out/bin/codex-code-mode-host"
    '';
    meta.mainProgram = "codex";
  }
