#!/usr/bin/env bash
# Updates Formula/ai-skills.rb in a checkout of kevin-lee/homebrew-tap in place and keeps the previous release as
# Formula/ai-skills@<previous>.rb. The formula is edited, not regenerated, so content added by hand in the tap is kept.
# The pinned copy gets the tap's versioned-formula form: the class is renamed to AiSkillsAT<digits> and
# `keg_only :versioned_formula` is added after `license`. Used by .github/workflows/release.yml and by hand. Does not
# commit.
#
# usage: scripts/update-formula.sh <version> <asset-dir> <tap-checkout>
#   <asset-dir> must have the 5 release binaries (aiskills-macos-26-arm64, aiskills-macos-15-arm64,
#   aiskills-macos-15-intel, aiskills-linux-arm64 and aiskills-linux-x86_64) of <version>.
set -euo pipefail

if [ "$#" -ne 3 ]; then
  echo "usage: $0 <version> <asset-dir> <tap-checkout>" >&2
  exit 2
fi

VERSION="$1"
ASSETS="$2"
TAP="$3"

BINS=(
  aiskills-macos-26-arm64
  aiskills-macos-15-arm64
  aiskills-macos-15-intel
  aiskills-linux-arm64
  aiskills-linux-x86_64
)
URL_PREFIX="https://github.com/kevin-lee/ai-skills/releases/download"

if ! [[ "$VERSION" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
  echo "error: version must be X.Y.Z: $VERSION" >&2
  exit 1
fi

FORMULA_DIR="$TAP/Formula"
CURRENT="$FORMULA_DIR/ai-skills.rb"
if [ ! -f "$CURRENT" ]; then
  echo "error: current formula not found: $CURRENT" >&2
  exit 1
fi

sha256_of() {
  if command -v sha256sum > /dev/null 2>&1; then
    sha256sum "$1" | awk '{print $1}'
  else
    shasum -a 256 "$1" | awk '{print $1}'
  fi
}

# version_in <file>: the version in the file's release URLs. All the URLs must have the same version.
version_in() {
  local versions
  versions="$(sed -n 's|^ *url "'"$URL_PREFIX"'/v\([^/]*\)/aiskills-[^"]*"$|\1|p' "$1" | sort -u)"
  if [ "$(printf '%s\n' "$versions" | grep -c .)" -ne 1 ]; then
    echo "error: expected exactly one release version in the URLs of $1, found: ${versions//$'\n'/ }" >&2
    return 1
  fi
  printf '%s\n' "$versions"
}

# check_shape <file> <version>: each binary has exactly one url line for <version> followed by a sha256 line.
check_shape() {
  local bin count
  for bin in "${BINS[@]}"; do
    count="$(awk -v url="url \"$URL_PREFIX/v$2/$bin\"" '
      { line = $0; sub(/^ +/, "", line) }
      expect_sha { if (line ~ /^sha256 "[0-9a-f]{64}"$/) found++; expect_sha = 0 }
      line == url { expect_sha = 1 }
      END { print found + 0 }
    ' "$1")"
    if [ "$count" -ne 1 ]; then
      echo "error: $1 does not have exactly one url and sha256 pair for $bin $2" >&2
      return 1
    fi
  done
}

PREV_VERSION="$(version_in "$CURRENT")"
check_shape "$CURRENT" "$PREV_VERSION"

# SHAS[i] is the checksum of BINS[i].
SHAS=()
for bin in "${BINS[@]}"; do
  if [ ! -f "$ASSETS/$bin" ]; then
    echo "error: release binary not found: $ASSETS/$bin" >&2
    exit 1
  fi
  SHAS+=("$(sha256_of "$ASSETS/$bin")")
done

if [ "$PREV_VERSION" = "$VERSION" ]; then
  echo "error: the formula is already at $VERSION. Check the tap by hand." >&2
  exit 1
fi

PINNED="$FORMULA_DIR/ai-skills@$PREV_VERSION.rb"
if [ -e "$PINNED" ]; then
  echo "error: already exists: $PINNED" >&2
  exit 1
fi

# The pinned copy of the current formula. The class line and the license line must each appear exactly once.
PINNED_CLASS="AiSkillsAT${PREV_VERSION//./}"
if ! awk -v class="$PINNED_CLASS" '
  $0 == "class AiSkills < Formula" {
    print "class " class " < Formula"
    header++
    next
  }
  /^  license / {
    print
    print ""
    print "  keg_only :versioned_formula"
    license++
    next
  }
  /^  keg_only / { keg++ }
  { print }
  END {
    if (header != 1 || license != 1 || keg != 0) exit 1
  }
' "$CURRENT" > "$PINNED.tmp"; then
  rm -f "$PINNED.tmp"
  echo "error: the current formula does not have the expected shape: $CURRENT" >&2
  exit 1
fi
mv "$PINNED.tmp" "$PINNED"

# The current formula: each url moves to the new version, and the sha256 line right after it gets the new checksum.
awk \
  -v prefix="$URL_PREFIX" \
  -v prev="$PREV_VERSION" \
  -v next_version="$VERSION" \
  -v shas="$(for i in "${!BINS[@]}"; do printf '%s=%s ' "${BINS[$i]}" "${SHAS[$i]}"; done)" '
  BEGIN {
    n = split(shas, pairs, " ")
    for (i = 1; i <= n; i++) {
      split(pairs[i], kv, "=")
      sha[kv[1]] = kv[2]
    }
  }
  pending != "" {
    if ($0 ~ /^ *sha256 "[0-9a-f]{64}"$/) {
      sub(/"[0-9a-f]{64}"/, "\"" sha[pending] "\"")
    }
    pending = ""
  }
  {
    line = $0
    sub(/^ +/, "", line)
    for (bin in sha) {
      if (line == "url \"" prefix "/v" prev "/" bin "\"") {
        sub("/v" prev "/", "/v" next_version "/")
        pending = bin
      }
    }
    print
  }
' "$CURRENT" > "$CURRENT.tmp"
mv "$CURRENT.tmp" "$CURRENT"

if [ "$(version_in "$CURRENT")" != "$VERSION" ]; then
  echo "error: failed to update the URLs in $CURRENT" >&2
  exit 1
fi
check_shape "$CURRENT" "$VERSION"
for i in "${!BINS[@]}"; do
  if ! grep -q "sha256 \"${SHAS[$i]}\"" "$CURRENT"; then
    echo "error: failed to update the sha256 of ${BINS[$i]} in $CURRENT" >&2
    exit 1
  fi
done

echo "Done. Generated:"
echo "  - $CURRENT"
echo "  - $PINNED"
echo "Previous: $PREV_VERSION"
