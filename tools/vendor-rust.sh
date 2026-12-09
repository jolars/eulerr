#!/usr/bin/env bash
set -euo pipefail
umask 022

cd "$(dirname "${BASH_SOURCE[0]}")/../src/rust"
override="$PWD/../../tools/vendor-agent-override.md"
staging=$(mktemp -d .vendor.XXXXXXXX)
trap 'rm -rf -- "$staging"' EXIT

cargo vendor --locked "$staging/vendor" >/dev/null

# Preserve upstream instructions because Cargo checksums include them.
find "$staging/vendor" -type f -name AGENTS.md -exec bash -c '
  override=$1
  shift
  for file do
    cp -- "$override" "${file%/*}/AGENTS.override.md" || exit
  done
' bash "$override" {} +

# Normalize archive metadata so reruns on the same lockfile are a no-op.
tar --sort=name --mtime=@0 --owner=0 --group=0 --numeric-owner --no-xattrs \
  -cJf "$staging/vendor.tar.xz" -C "$staging" vendor
mv "$staging/vendor.tar.xz" vendor.tar.xz
