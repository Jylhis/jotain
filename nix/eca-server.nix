# Prebuilt Editor Code Assistant (ECA) server binary.
#
# For the eca-emacs client (lisp/init-ai.el), which otherwise downloads
# the server on first `M-x eca'. It finds `eca' on $PATH, so no
# `eca-custom-command' is needed.
{ pkgs }:
let
  inherit (pkgs) lib stdenv;

  version = "0.177.1";

  baseUrl = "https://github.com/editor-code-assistant/eca/releases/download/${version}";

  # Hashes are each asset's `.sha256' sidecar on the release page.
  # x86_64-linux uses the static build; aarch64-linux is dynamic and
  # gets autoPatchelf below.
  sources = {
    x86_64-linux = {
      asset = "eca-native-static-linux-amd64.zip";
      sha256 = "e51df73979bb7ccef1de14e463afb61d5d0d3e460d15d511f0103ba847d324b4";
    };
    aarch64-linux = {
      asset = "eca-native-linux-aarch64.zip";
      sha256 = "cc54ba7b4394bfa256f8a084c8ebefa1dbd4a8f35d2b1a657ed88d4208782a43";
    };
  };

  source =
    sources.${stdenv.hostPlatform.system}
      or (throw "eca-server: unsupported system ${stdenv.hostPlatform.system}");
in
stdenv.mkDerivation {
  pname = "eca";
  inherit version;

  src = pkgs.fetchurl {
    url = "${baseUrl}/${source.asset}";
    inherit (source) sha256;
  };

  nativeBuildInputs = [
    pkgs.unzip
  ]
  ++ lib.optional stdenv.hostPlatform.isLinux pkgs.autoPatchelfHook;

  buildInputs = lib.optionals stdenv.hostPlatform.isLinux [
    stdenv.cc.cc.lib
    pkgs.zlib
  ];

  # The archive holds a single native binary named `eca'.
  sourceRoot = ".";
  dontConfigure = true;
  dontBuild = true;

  installPhase = ''
    runHook preInstall
    install -Dm755 eca "$out/bin/eca"
    runHook postInstall
  '';

  passthru.updateScript = ./update-eca-server.sh;

  meta = {
    description = "Editor Code Assistant (ECA) server — AI pair-programming backend";
    homepage = "https://github.com/editor-code-assistant/eca";
    license = lib.licenses.asl20;
    mainProgram = "eca";
    platforms = builtins.attrNames sources;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
}
