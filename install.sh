#!/bin/sh
# theater-repl installer.
#
#   curl -fsSL https://raw.githubusercontent.com/colinrozzi/wisp/main/install.sh | sh
#   ... | sh -s -- v0.1.50            # a named release instead of the latest
#   ... | sh -s -- v0.1.50 SHA256     # and check it against this sha256
#
# Downloads a prebuilt, self-contained `theater-repl` into ~/.local/bin. The binary
# carries its own actor + Theater runtime, so nothing else is needed: run
# `theater-repl` and it serves a live REPL on 127.0.0.1:7777.
#
# The download is checked before it's installed. Its expected sha256 is the second
# argument if given (a pin kept somewhere you trust), else the release's
# theater-repl-linux-x86_64.sha256, else the asset's digest as GitHub's API reports
# it (releases before the .sha256 file). A mismatch, or no sha256 at all, installs
# nothing.
set -eu

REPO="colinrozzi/wisp"
BIN="theater-repl"
DEST="${THEATER_REPL_BIN:-$HOME/.local/bin}"
VERSION="${1:-latest}"
EXPECT="${2:-}"

case "$VERSION" in
  latest | v[0-9]*.[0-9]*.[0-9]*) ;;
  *) echo "version: latest or vX.Y.Z, not '$VERSION'" >&2; exit 1 ;;
esac
case "$EXPECT" in
  "") ;;
  *[!0-9a-f]*) echo "sha256: 64 lowercase hex digits, not '$EXPECT'" >&2; exit 1 ;;
  *) [ ${#EXPECT} -eq 64 ] || { echo "sha256: 64 lowercase hex digits, not '$EXPECT'" >&2; exit 1; } ;;
esac

os="$(uname -s)"
arch="$(uname -m)"
case "$os-$arch" in
  Linux-x86_64 | Linux-amd64) asset="theater-repl-linux-x86_64" ;;
  *)
    echo "no prebuilt theater-repl for $os-$arch." >&2
    echo "build from source: https://github.com/$REPO (wisp/actor)" >&2
    exit 1
    ;;
esac

if [ "$VERSION" = latest ]; then
  base="https://github.com/$REPO/releases/latest/download"
  api="https://api.github.com/repos/$REPO/releases/latest"
else
  base="https://github.com/$REPO/releases/download/$VERSION"
  api="https://api.github.com/repos/$REPO/releases/tags/$VERSION"
fi
url="$base/$asset"
echo "downloading $asset ($VERSION) ..."
mkdir -p "$DEST"
tmp="$(mktemp)"
if ! curl -fSL --progress-bar "$url" -o "$tmp"; then
  echo "download failed: $url" >&2
  echo "(is there such a release? see https://github.com/$REPO/releases)" >&2
  rm -f "$tmp"
  exit 1
fi

from="the second argument"
if [ -z "$EXPECT" ]; then
  EXPECT="$(curl -fsSL "$url.sha256" 2>/dev/null | cut -c1-64)" && from="$asset.sha256" || EXPECT=""
fi
if [ -z "$EXPECT" ]; then
  # only releases from before the .sha256 file get here, and each has one asset, so the
  # release's only sha256 digest is this asset's
  EXPECT="$(curl -fsSL "$api" 2>/dev/null | grep -o '"digest": *"sha256:[0-9a-f]*"' | head -n 1 | sed 's/.*sha256://; s/"//')" && from="GitHub's digest" || EXPECT=""
fi
if [ ${#EXPECT} -ne 64 ]; then
  echo "no sha256 to check $asset against: pass one as the second argument" >&2
  rm -f "$tmp"
  exit 1
fi
got="$(sha256sum "$tmp" | cut -c1-64)"
if [ "$got" != "$EXPECT" ]; then
  echo "sha256 mismatch: got $got, expected $EXPECT ($from); nothing installed" >&2
  rm -f "$tmp"
  exit 1
fi
echo "sha256 $got matches $from"
chmod +x "$tmp"
mv "$tmp" "$DEST/$BIN"
echo "installed $DEST/$BIN"

case ":$PATH:" in
  *":$DEST:"*) ;;
  *) echo "note: $DEST is not on your PATH — add it:  export PATH=\"$DEST:\$PATH\"" ;;
esac

cat <<EOF

done. usage:

  $BIN serve &                     # start the daemon (holds sessions) on :7777
  id=\$($BIN new)                   # create a session, capture its id
  $BIN eval \$id '(i32.add (i32.const 40) (i32.const 2))'   # => 42
  $BIN eval \$id -  <<'LISP'        # or pipe a form on stdin (no quoting)
  (define greet (lambda (who) (string-append "hi " who)))
  LISP
  $BIN list                        # sessions on the daemon
  $BIN eval \$id '(help)'           # catalog of Theater host verbs
EOF
