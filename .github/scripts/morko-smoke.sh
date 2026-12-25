#!/usr/bin/env bash
# The package manager as a user runs it (design §10, M4): the two published
# binaries, a path dependency, the lock they write, and the two flags a build
# server passes.  No registry and no network, so the check is the same on every
# machine and cannot fail because a host is down.
#
# usage: morko-smoke.sh <directory with marran and morko-exe>
set -euo pipefail

bin="${1:?usage: morko-smoke.sh <directory with marran and morko-exe>}"
# A path that came from `stack path` is a Windows one under Git Bash, where
# `cd` needs the other spelling.
if command -v cygpath >/dev/null 2>&1; then
  bin="$(cygpath -u "$bin")"
fi
bin="$(cd "$bin" && pwd)"

# Windows installs the executables with the suffix; the release unpacks the
# platform's own spelling, so both are accepted.
resolve() {
  if [ -x "$bin/$1" ]; then
    printf '%s\n' "$bin/$1"
  elif [ -x "$bin/$1.exe" ]; then
    printf '%s\n' "$bin/$1.exe"
  else
    echo "morko-smoke: no $1 in $bin" >&2
    exit 2
  fi
}

marran="$(resolve marran)"
morko="$(resolve morko-exe)"

say() {
  printf 'morko-smoke: %s\n' "$1"
}

fail() {
  printf 'morko-smoke: %s\n' "$1" >&2
  exit 1
}

work="${TMPDIR:-/tmp}/morko-smoke.$$"
cleanup() { rm -rf "$work"; }
trap cleanup EXIT
mkdir -p "$work/app" "$work/local"

cat >"$work/local/morko.av" <<'EOF'
name "local"
version "0.1.0"
marr "^0.3.0"
EOF

cat >"$work/local/Widgets.marr" <<'EOF'
module Widgets [draw]
import @native Strings [++]

funct draw (s String) : String = 'drawn ' `++` s
EOF

cat >"$work/app/morko.av" <<'EOF'
name "app"
version "0.1.0"
marr "^0.3.0"

deps {
  path [ { name "local" path "../local" } ]
}
EOF

cat >"$work/app/main.marr" <<'EOF'
module Main
import @native Output [sayn]
import @local Widgets [draw]

funct main () : {Output} () =
  sayn (draw 'a line')
EOF

export PATH="$bin:$PATH"

# A cache of its own, so the run neither reads nor leaves anything in the
# user's: the offline refusal below must not depend on what this machine
# happened to fetch earlier.  `cygpath` is how a Git Bash path becomes a
# Windows one for a native binary.
export XDG_CACHE_HOME="$(cygpath -m "$work/cache" 2>/dev/null || printf '%s' "$work/cache")"

# 1. The compiler does not read the manifest: the module is not there until the
#    package manager puts it where the loader looks.
if (cd "$work/app" && "$marran" build >/dev/null 2>&1); then
  fail "the compiler built a program whose package was never fetched"
fi
say "the compiler refuses a program without its package"

# 2. A resolution writes the lock, materialises the package and builds.
(cd "$work/app" && "$morko" build >/dev/null) ||
  fail "\`morko build\` failed"
[ -f "$work/app/morko.lock" ] || fail "\`morko build\` wrote no lock"
grep -q 'local' "$work/app/morko.lock" || fail "the lock does not name the path dependency"
say "a path dependency builds through \`morko build\`"

# 3. The two flags of a build server: the lock answers, and nothing is fetched.
(cd "$work/app" && "$morko" build --locked --offline >/dev/null) ||
  fail "\`morko build --locked --offline\` failed with a warm tree"
say "\`--locked --offline\` builds from the lock"

# 4. Offline is not a lie: an uncached registry package is refused, not
#    fetched.
mkdir -p "$work/cold"
cat >"$work/cold/morko.av" <<'EOF'
name "cold"
version "0.1.0"
marr "^0.3.0"

deps {
  registry { tui "^0.1" }
}
EOF

if (cd "$work/cold" && "$morko" build --offline >"$work/cold.log" 2>&1); then
  fail "an offline build fetched a page it did not have"
fi
grep -q 'not cached' "$work/cold.log" || fail "the offline refusal does not say it is not cached"
say "an offline build refuses a page it does not have"

say "ok"
