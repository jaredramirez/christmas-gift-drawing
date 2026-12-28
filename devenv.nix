{ pkgs, ... }:
let
  # Roc publishes prebuilt binaries, so each platform's release tarball is used as-is
  rocReleases = {
    x86_64-linux = {
      target = "linux_x86_64";
      sha256 = "40f3e43f762dbf18597201739a6f645badcd05edbf9ea353805c5453a9336cfd";
    };
    aarch64-linux = {
      target = "linux_arm64";
      sha256 = "635c38a0128fdc77cfe4f225ecd2e213e24f04fe65e3ccbafea5ca20e041d01f";
    };
    x86_64-darwin = {
      target = "macos_x86_64";
      sha256 = "12ac24a0eea147134d74b060746388e7f1981db996c2fbeb47c21f2fafd9ca45";
    };
    aarch64-darwin = {
      target = "macos_apple_silicon";
      sha256 = "6143ed7eb2b5bebaefa6c4b48f97dede0e97644d4fde076b6258076cbecfc504";
    };
  };
  rocRelease =
    rocReleases.${pkgs.stdenv.hostPlatform.system}
      or (throw "no roc release for ${pkgs.stdenv.hostPlatform.system}");
  roc = pkgs.stdenvNoCC.mkDerivation rec {
    pname = "roc";
    version = "0.1.0";
    src = pkgs.fetchurl {
      url = "https://github.com/roc-lang/roc/releases/download/${version}/roc-${rocRelease.target}-${version}.tar.gz";
      inherit (rocRelease) sha256;
    };
    # The macOS tarballs ship a darwin/ sysroot next to the binary, so keep the whole directory together
    installPhase = ''
      mkdir -p $out/libexec/roc $out/bin
      cp -r . $out/libexec/roc
      chmod +x $out/libexec/roc/roc
      ln -s $out/libexec/roc/roc $out/bin/roc
    '';
  };
in
{
  packages = [
    pkgs.just
    roc
  ];

  enterTest = "just test";
}
