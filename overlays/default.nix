final: prev: {
  fourmolu = final.callPackage ./fourmolu.nix { };

  # Temporary workaround for GHC 9.12.4 boot-lib bounds in hadolint's deps
  # (language-docker: time <1.14, spdx: Cabal-syntax <3.13 || >=3.16.1).
  # Remove once nixos-unstable picks up the upstream jailbreaks.
  hadolint =
    let
      hp = prev.haskellPackages.extend (
        _hfinal: hprev: {
          language-docker = prev.haskell.lib.compose.doJailbreak hprev.language-docker;
          spdx = prev.haskell.lib.compose.doJailbreak hprev.spdx;
        }
      );
    in
    prev.haskell.lib.compose.justStaticExecutables hp.hadolint;

  talosctl = prev.talosctl.overrideAttrs (old: rec {
    version = "1.13.3";
    src = final.fetchFromGitHub {
      owner = "siderolabs";
      repo = "talos";
      tag = "v${version}";
      hash = "sha256-6WjjJXgsgLzE30VEpnl163nw4wjs8stRd7EGKFlSOoY=";
    };
    vendorHash = "sha256-TyBitraiVyjgfQnx2Yehd+81IDeJtjpHPx7MhJ/4uBE=";
  });
}
