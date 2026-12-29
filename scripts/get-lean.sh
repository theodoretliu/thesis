#!/usr/bin/env bash
# Install the Lean that proofs/lean-toolchain names, for scripts/test.sh. It
# goes in proofs/_lean of the primary checkout, which every worktree uses, like
# the opam switch at checker/_opam. Nothing outside the repository changes. It's
# a download of 0.7 GB, and takes 3 GB. To remove it, delete proofs/_lean.
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"
primary=$(dirname "$(cd "$(git rev-parse --git-common-dir)" && pwd)")
version=$(sed 's/.*:v//' proofs/lean-toolchain)
case "$(uname -s)-$(uname -m)" in
  Darwin-arm64) name=darwin_aarch64 ;;
  Darwin-x86_64) name=darwin ;;
  Linux-aarch64) name=linux_aarch64 ;;
  Linux-x86_64) name=linux ;;
  *) echo "get-lean: no Lean for $(uname -sm)" >&2; exit 1 ;;
esac
# from https://github.com/leanprover/lean4/releases. Update them with the version
case "$version-$name" in
  4.37.1-darwin_aarch64) sum=0df6123af7fc756bd9f5688afebf700f1bf6412d997e581b27e341afb45c8a75 ;;
  4.37.1-darwin) sum=ec5de78c1ee5749b68de230e7181211d99ab79517b674d63f05ddeee94682b27 ;;
  4.37.1-linux_aarch64) sum=58a922df91f3ffb084639f0cacc2cf370716c520a41d26c2a4da7e22fc31078f ;;
  4.37.1-linux) sum=dd354d8f12414de3ca9c53290c70c38f4272bd6d6c9b659da24fd3438873bea1 ;;
  *) echo "get-lean: add the checksum of Lean $version for $name to $0" >&2; exit 1 ;;
esac
to=$primary/proofs/_lean/$version
[[ ! -x $to/bin/lake ]] || { echo "Lean $version is in $to"; exit 0; }
command -v zstd > /dev/null || { echo "get-lean: needs zstd (brew install zstd)" >&2; exit 1; }
mkdir -p "$primary/proofs/_lean"
tmp=$(mktemp -d "$primary/proofs/_lean/tmp.XXXXXX"); trap 'rm -rf "$tmp"' EXIT
curl -fL --progress-bar -o "$tmp/lean.tar.zst" \
  "https://github.com/leanprover/lean4/releases/download/v$version/lean-$version-$name.tar.zst"
echo "$sum  $tmp/lean.tar.zst" | shasum -a 256 -c - > /dev/null || { echo "get-lean: wrong checksum" >&2; exit 1; }
zstd -dc "$tmp/lean.tar.zst" | tar -x -C "$tmp"
mv "$tmp/lean-$version-$name" "$to"
echo "installed Lean $version in $to"
