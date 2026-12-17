{
  lib,
  rustPlatform,
  fetchFromGitHub,
  makeWrapper,
  pkg-config,
  dbus,
  libglvnd,
  libx11,
  libxcursor,
  libxi,
  libxkbcommon,
  libxrandr,
  openssl,
  pipewire,
  sqlite,
  vulkan-loader,
  wayland,
  xdg-utils,
  zstd,
}:

rustPlatform.buildRustPackage (finalAttrs: {
  pname = "degenview";
  version = "0.6.0-rc.55";

  src = fetchFromGitHub {
    owner = "degenview";
    repo = "degenview";
    tag = "v${finalAttrs.version}";
    hash = "sha256-azN/C98FhCQN8QkahKrRHNWOKmCONInEx6bcVsyumfA=";
  };
  cargoHash = "sha256-I7RQaF8/PIKKU4HLWrjI+TKDvul2xWIFfl0mVfEXFkM=";
  cargoBuildFlags = [ "--bin" "degenview" ];

  nativeBuildInputs = [ makeWrapper pkg-config ];
  buildInputs = [ openssl sqlite zstd ];

  # Build the desktop app; upstream runs the test suite separately.
  doCheck = false;

  postInstall = ''
    install -Dm644 packaging/degenview.desktop "$out/share/applications/degenview.desktop"
    install -Dm644 assets/brand/DegenView-512-rounded.png \
      "$out/share/icons/hicolor/512x512/apps/degenview.png"
    install -Dm644 -t "$out/share/licenses/degenview" assets/fonts/OFL-*.txt

    wrapProgram "$out/bin/degenview" \
      --prefix PATH : ${lib.makeBinPath [ pipewire xdg-utils ]} \
      --prefix LD_LIBRARY_PATH : ${lib.makeLibraryPath [
        dbus
        libglvnd
        libx11
        libxcursor
        libxi
        libxkbcommon
        libxrandr
        vulkan-loader
        wayland
      ]}
  '';

  meta = {
    description = "Native market charting application";
    homepage = "https://degenview.app/";
    license = lib.licenses.gpl3Only;
    mainProgram = "degenview";
    platforms = [ "x86_64-linux" "aarch64-linux" ];
  };
})
