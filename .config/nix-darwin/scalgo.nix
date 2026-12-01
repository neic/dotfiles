{ pkgs, ... }: {
  environment.systemPackages = with pkgs; [
    sadmin
    (writeShellScriptBin "sa" ''
      set -euo pipefail
      if ! sadmin auth --no-prompt; then
        SADMIN_PASS="$(passage scalgo/sadmin.scalgo.com | head -n1)" sadmin auth
      fi
      "$HOME/.ssh/load_key.sh"
    '')
  ];
}
