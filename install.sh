#!/bin/sh
# theater-repl installer.
#
#   curl -fsSL https://raw.githubusercontent.com/colinrozzi/wisp/main/install.sh | sh
#   ... | sh -s -- v0.1.50                  # a named release instead of the latest
#   ... | sh -s -- v0.1.50 SHA256 [SIZE]    # and check it against this sha256 (and size)
#   ... | sh -s -- --check v0.1.50 SHA256   # only say whether it's the one installed
#   ... | sh -s -- --mcp                    # theater-repl-mcp, the MCP server for agents,
#                                           # in place of theater-repl (with any of these)
#
# Downloads a prebuilt, self-contained `theater-repl` into ~/.local/bin (or
# $THEATER_REPL_BIN), for Linux x86_64 or macOS (Apple silicon or Intel). The binary
# carries its own actor + Theater runtime, so nothing else is needed: in a folder with a
# `.theater-repl.toml` (it may be empty), `theater-repl serve` runs its daemon.
#
# Releases are kept side by side as theater-repl-vX.Y.Z, and `theater-repl` is a symlink
# to the one in use, swapped in one rename. Rolling back is installing an older version:
# when its file is already there it's checked, not downloaded again. A plain file at
# `theater-repl` (an older install) is kept first, as theater-repl-<its version>.
#
# Each download is checked before it's used. Its expected sha256 is the second argument
# if given (a pin kept somewhere you trust), else the release's
# <asset>.sha256 (theater-repl-linux-x86_64.sha256, ...), else the asset's digest as
# GitHub's API reports it (releases before the .sha256 file). A third argument is the expected size in bytes. A
# mismatch, or no sha256 at all, installs nothing.
#
# The new binary's `version` must name the release. As root it isn't run, unless
# --run-as USER says whom to run it as: an installer running as root never runs a
# binary it just downloaded as root.
set -eu

REPO="colinrozzi/wisp"
BIN="theater-repl"
DEST="${THEATER_REPL_BIN:-$HOME/.local/bin}"

die() { echo "$*" >&2; exit 1; }
check=0
runas=""
while [ $# -gt 0 ]; do
  case "$1" in
    --check) check=1; shift ;;
    --mcp) BIN="theater-repl-mcp"; shift ;;
    --run-as) [ $# -ge 2 ] || die "--run-as needs a user"; runas="$2"; shift 2 ;;
    --) shift; break ;;
    -*) die "unknown option $1" ;;
    *) break ;;
  esac
done
VERSION="${1:-latest}"
EXPECT="${2:-}"
SIZE="${3:-}"

is_tag() { case "$1" in v[0-9]*.[0-9]*.[0-9]*) case "${1#v}" in *[!0-9.]*) return 1 ;; esac ;; *) return 1 ;; esac; }
[ "$VERSION" = latest ] || is_tag "$VERSION" || die "version: latest or vX.Y.Z, not '$VERSION'"
case "$EXPECT" in
  "") ;;
  *[!0-9a-f]*) die "sha256: 64 lowercase hex digits, not '$EXPECT'" ;;
  *) [ ${#EXPECT} -eq 64 ] || die "sha256: 64 lowercase hex digits, not '$EXPECT'" ;;
esac
case "$SIZE" in *[!0-9]*) die "size: a number of bytes, not '$SIZE'" ;; esac

os="$(uname -s)"
arch="$(uname -m)"
case "$os-$arch" in
  Linux-x86_64 | Linux-amd64) asset="$BIN-linux-x86_64" ;;
  Darwin-arm64 | Darwin-aarch64) asset="$BIN-darwin-aarch64" ;;
  Darwin-x86_64) asset="$BIN-darwin-x86_64" ;;
  *)
    echo "no prebuilt $BIN for $os-$arch." >&2
    echo "build from source: https://github.com/$REPO (wisp/actor)" >&2
    exit 1
    ;;
esac

if [ "$VERSION" = latest ]; then
  # the tag /releases/latest redirects to, so the rest names one release
  VERSION="$(curl -fsSI --proto =https "https://github.com/$REPO/releases/latest" | tr -d '\r' |
    sed -n 's|^[Ll]ocation: .*/releases/tag/\(v[0-9.]*\)$|\1|p' | head -n 1)"
  is_tag "$VERSION" || die "couldn't tell which release is the latest"
fi
base="https://github.com/$REPO/releases/download/$VERSION"
api="https://api.github.com/repos/$REPO/releases/tags/$VERSION"
link="$DEST/$BIN"
target="$DEST/$BIN-$VERSION"

# macOS has shasum, not sha256sum
if command -v sha256sum >/dev/null 2>&1; then sum() { sha256sum "$1" | cut -c1-64; }; else sum() { shasum -a 256 "$1" | cut -c1-64; }; fi
# The first line a binary's `version` prints; nothing when it isn't run (as root without
# --run-as).
version_of() {
  if [ -n "$runas" ]; then
    # shellcheck disable=SC2016 # the binary is $0 of that sh, not expanded here
    if command -v runuser >/dev/null 2>&1; then runuser -u "$runas" -- "$1" version; else su -s /bin/sh "$runas" -c '"$0" version' "$1"; fi
  elif [ "$(id -u)" = 0 ]; then
    return 0
  else
    "$1" version
  fi 2>/dev/null | head -n 1
}

if [ "$check" = 1 ]; then
  if [ -n "$EXPECT" ]; then
    [ -e "$link" ] && [ "$(sum "$link")" = "$EXPECT" ] && { echo "$link is $VERSION (sha256 $EXPECT)"; exit 0; }
  elif [ -L "$link" ] && [ "$(readlink "$link")" = "$BIN-$VERSION" ]; then
    echo "$link is $VERSION"; exit 0
  fi
  echo "$link is not $VERSION"; exit 1
fi

mkdir -p "$DEST"
from="the second argument"
if [ -z "$EXPECT" ]; then
  EXPECT="$(curl -fsSL --proto =https "$base/$asset.sha256" 2>/dev/null | cut -c1-64)" && from="$asset.sha256" || EXPECT=""
fi
if [ -z "$EXPECT" ]; then
  # only releases from before the .sha256 file get here, and each has one asset, so the
  # release's only sha256 digest is this asset's
  EXPECT="$(curl -fsSL --proto =https "$api" 2>/dev/null | grep -o '"digest": *"sha256:[0-9a-f]*"' | head -n 1 | sed 's/.*sha256://; s/"//')" && from="GitHub's digest" || EXPECT=""
fi
[ ${#EXPECT} -eq 64 ] || die "no sha256 to check $asset against: pass one as the second argument"

# the file to use: the one beside the others when it's already right, else a download
good() { [ "$(sum "$1")" = "$EXPECT" ] && { [ -z "$SIZE" ] || [ "$(wc -c < "$1" | tr -d ' ')" = "$SIZE" ]; }; }
if [ -f "$target" ] && good "$target"; then
  echo "$target is already here, sha256 $EXPECT ($from)"
else
  url="$base/$asset"
  echo "downloading $asset ($VERSION) ..."
  tmp="$(mktemp "$DEST/.$BIN-$VERSION.XXXXXX")"
  trap 'rm -f "$tmp"' EXIT
  if ! curl -fSL --proto =https --progress-bar "$url" -o "$tmp"; then
    die "download failed: $url (is there such a release? see https://github.com/$REPO/releases)"
  fi
  got="$(sum "$tmp")"
  [ "$got" = "$EXPECT" ] || die "sha256 mismatch: got $got, expected $EXPECT ($from); nothing installed"
  if [ -n "$SIZE" ]; then
    n="$(wc -c < "$tmp" | tr -d ' ')"
    [ "$n" = "$SIZE" ] || die "size mismatch: got $n bytes, expected $SIZE; nothing installed"
  fi
  echo "sha256 $got matches $from"
  chmod 755 "$tmp"
  mv -f "$tmp" "$target"
  trap - EXIT
fi
if [ "$(id -u)" = 0 ] && [ -z "$runas" ]; then
  echo "running as root without --run-as: not running $target to ask its version"
else
  v="$(version_of "$target")"
  [ "$v" = "$VERSION" ] || die "$target says it is '$v', not $VERSION; $link not changed"
fi

if [ -L "$link" ] && [ "$(readlink "$link")" = "$BIN-$VERSION" ]; then
  echo "$link is already $VERSION"
  exit 0
fi
# an older plain-file install is kept beside the others before the link replaces it
if [ -f "$link" ] && [ ! -L "$link" ]; then
  old="$(version_of "$link")"
  if is_tag "$old" && [ ! -e "$DEST/$BIN-$old" ]; then keep="$DEST/$BIN-$old"; else keep="$DEST/$BIN.bak-$(sum "$link" | cut -c1-12)"; fi
  cp -p "$link" "$keep"
  echo "kept the old $link as $keep"
fi
ln -sfn "$BIN-$VERSION" "$DEST/.$BIN.link.$$"
mv -f "$DEST/.$BIN.link.$$" "$link"
echo "installed $link -> $BIN-$VERSION"

case ":$PATH:" in
  *":$DEST:"*) ;;
  *) echo "note: $DEST is not on your PATH — add it:  export PATH=\"$DEST:\$PATH\"" ;;
esac

if [ "$BIN" = theater-repl-mcp ]; then
  [ -x "$DEST/theater-repl" ] || command -v theater-repl >/dev/null 2>&1 ||
    echo "note: it needs theater-repl too: run this again without --mcp"
  cat <<EOF

done. to add it to Claude Code, in a project (a folder with a .theater-repl.toml):

  claude mcp add theater-repl -- theater-repl-mcp

more: https://github.com/$REPO/blob/main/wisp/actor/README.md
EOF
  exit 0
fi

cat <<EOF

done. usage:

  cd my-project
  touch .theater-repl.toml                 # makes the folder a project; empty is enough

  $BIN serve                       # the project's daemon, for as long as this terminal

then, in another terminal, in the same folder:

  $BIN eval - <<'LISP'
(define greet (lambda (who) (string-append "hi " who)))
(greet "theater")
LISP
  $BIN eval '(greet "again")'      # the same live session
  $BIN eval '(help)'               # catalog of Theater host verbs
  $BIN down                        # stop the project's daemon

without a project: $BIN serve, then new and eval ID, on 127.0.0.1:7777.
more: https://github.com/$REPO/blob/main/wisp/actor/README.md
EOF
