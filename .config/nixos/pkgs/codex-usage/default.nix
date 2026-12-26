{ lib, buildNpmPackage, nodejs_24, makeWrapper }:

buildNpmPackage {
  pname = "codex-usage";
  version = "0.1.1";
  nodejs = nodejs_24;

  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./openai-usage.mjs
      ./package.json
      ./package-lock.json
    ];
  };

  npmDepsHash = "sha256-2Adl7F0Rt6zYSSwTtHgazfkzt7ujUM6a0+LiyMV5thc=";
  dontNpmBuild = true;
  nativeBuildInputs = [ makeWrapper ];

  installPhase = ''
    runHook preInstall

    mkdir -p "$out/lib/codex-usage" "$out/bin"
    cp -r openai-usage.mjs node_modules "$out/lib/codex-usage/"
    makeWrapper ${lib.getExe nodejs_24} "$out/bin/codex-usage" \
      --add-flags "$out/lib/codex-usage/openai-usage.mjs"

    runHook postInstall
  '';

  meta.mainProgram = "codex-usage";
}
