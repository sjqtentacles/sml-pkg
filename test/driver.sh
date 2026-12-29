#!/bin/sh
# Tests for the impure CLI (cli/). Usage: sh test/driver.sh bin/sml-pkg
# Local git repositories stand in for github.com, so no network is used.
# Needs git 2.31 or newer (GIT_CONFIG_COUNT) and mlton.
set -u
BIN=$(cd "$(dirname "$1")" && pwd)/$(basename "$1")
TMP=$(mktemp -d) || exit 1
trap 'rm -rf "$TMP"' EXIT
fail=0
ok() { # ok NAME: reports the status of the command run just before
  if [ $? -eq 0 ]; then echo "  ok   $1"; else echo "  FAIL $1"; fail=1; fi
}

GIT_CONFIG_COUNT=1
GIT_CONFIG_KEY_0="url.file://$TMP/remote/.insteadOf"
GIT_CONFIG_VALUE_0="https://github.com/"
export GIT_CONFIG_COUNT GIT_CONFIG_KEY_0 GIT_CONFIG_VALUE_0

# package NAME [DEP]: a repository in the smlpkg layout under $TMP/remote
package() {
  repo=$TMP/remote/o/$1.git; sub=$repo/lib/github.com/o/$1
  mkdir -p "$sub"
  dep=${2:+"  github.com/o/$2"}
  printf 'package github.com/o/%s\n\nrequire {\n%s\n}\n' "$1" "$dep" > "$repo/sml.pkg"
  echo "val $1 = 1" > "$sub/$1.sml"
  echo "$1.sml" > "$sub/sources.mlb"
  echo readme > "$repo/README.md"
  git -C "$repo" init -q
  git -C "$repo" add .
  git -C "$repo" -c user.name=t -c user.email=t@example.invalid commit -q -m "$1"
}
package beta
package alpha beta

mkdir "$TMP/empty" "$TMP/app"

echo "errors:"
cd "$TMP/empty" || exit 1
out=$("$BIN" resolve 2>&1); rc=$?
[ $rc -eq 1 ] && [ "$out" = "sml-pkg: cannot open ./sml.pkg" ]; ok "missing sml.pkg is reported"

echo "sync:"
cd "$TMP/app" || exit 1
printf 'package github.com/o/sml-app\n\nrequire {\n  github.com/o/alpha\n}\n' > sml.pkg
out=$("$BIN" sync --dry-run 2>&1)
[ "$out" = "would fetch github.com/o/alpha -> lib/github.com/o/alpha" ] && [ ! -e lib ]; ok "dry run reports and writes nothing"
"$BIN" sync >/dev/null 2>&1; ok "sync succeeds"
[ -f lib/github.com/o/alpha/sources.mlb ]; ok "package subtree is at lib/<path>"
[ ! -e lib/github.com/o/alpha/README.md ] && [ ! -e lib/github.com/o/alpha/lib ]; ok "rest of the repository is not vendored"
[ -f lib/github.com/o/beta/sources.mlb ]; ok "requires of a fetched package are fetched"
[ ! -e lib/.sml-pkg-staging ]; ok "staging directory is removed"
[ "$("$BIN" sync 2>&1)" = "all dependencies present." ]; ok "second sync has nothing to do"
"$BIN" mlb | tail -2 | tr '\n' ' ' | grep -q 'o/beta/sources.mlb .*o/alpha/sources.mlb '; ok "mlb lists dependencies first"

echo "build:"
printf '$(SML_LIB)/basis/basis.mlb\nlib/github.com/o/beta/sources.mlb\napp.sml\n' > app.mlb
printf '%s\n' 'val () = print ("app " ^ Int.toString beta ^ "\n")' > app.sml
"$BIN" build app.mlb >/dev/null 2>&1; ok "build succeeds without an existing bin/"
[ "$(./bin/sml-app 2>/dev/null)" = "app 1" ]; ok "bin/<repo> is the program"
[ ! -e bin/sml-pkg ]; ok "no bin/sml-pkg is written"
"$BIN" build >/dev/null 2>&1; [ $? -eq 1 ]; ok "build without a program is an error"

echo "failed fetch:"
mkdir -p "$TMP/bad" && cd "$TMP/bad" || exit 1
printf 'package a\nrequire {\n  github.com/o/../../x\n}\n' > sml.pkg
"$BIN" sync >/dev/null 2>&1; [ $? -eq 1 ] && [ ! -e lib ]; ok "path outside lib/github.com/<owner>/<repo> is refused"
printf 'package a\nrequire {\n  github.com/o/none\n}\n' > sml.pkg
"$BIN" sync >/dev/null 2>&1; [ $? -eq 1 ] && [ ! -e lib/github.com/o/none ] && [ ! -e lib/.sml-pkg-staging ]; ok "failed clone leaves nothing behind"

exit $fail
