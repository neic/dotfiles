#!/bin/sh
# Load the key *together with its certificate* into the agent. The certificate
# is required by hosts that mandate cert auth (e.g. c01), and only travels with
# a forwarded agent if it was added alongside the key. `ssh-add -` (stdin) cannot
# attach a certificate, so decrypt to a private temp file that sits next to the
# cert, add both, then remove the file.
ssh-add -l 2>/dev/null | grep -q "ED25519-CERT" && exit 0
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
age -d -i ~/.passage/identities ~/.ssh/id_ed25519.age > "$tmp/id_ed25519" || exit 1
cp ~/.ssh/id_ed25519-cert.pub "$tmp/id_ed25519-cert.pub"
chmod 600 "$tmp/id_ed25519"
ssh-add -q -t 300 "$tmp/id_ed25519"

