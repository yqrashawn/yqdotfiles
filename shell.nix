# Flake's devShell for non-flake-enabled nix instances
# as documented at https://nixos.wiki/wiki/Flakes
(import
  (
    # pinned here: the flake no longer has a flake-compat input
    fetchTarball {
      url = "https://github.com/edolstra/flake-compat/archive/9100a0f413b0c601e0533d1d94ffd501ce2e7885.tar.gz";
      sha256 = "sha256-CIVLLkVgvHYbgI2UpXvIIBJ12HWgX+fjA8Xf8PUmqCY=";
    }
  )
  { src = ./.; }).shellNix.default
