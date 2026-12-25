#!/bin/sh
# Build the user manual, livres/test.pdf, from the current state of the sources.
#
#   ./run-test.sh [mkBook options, such as -v]
#
# GW_BIN: folder of the GeneWeb binaries, by default the distribution of the
# geneweb repository next to this one.
# Exit code: the one of mkBook (0 complete, 1 failure, 3 pages are missing).

cd "$(dirname "$0")" || exit 1
ROOT=$(pwd)
GW_BIN=${GW_BIN:-$ROOT/../geneweb/distribution/gw}
GW_BIN=$(cd "$GW_BIN" 2> /dev/null && pwd)
export GW_BIN
BASES=$ROOT/bases
DIST=$BASES/gw2l_dist

fail() {
  echo "run-test.sh: $1" >&2
  exit 1
}

[ -x "$GW_BIN/gwd" ] || fail "gwd not found. Set GW_BIN, or run make distrib in geneweb"
[ -d "$BASES/images" ] && [ -d "$BASES/src" ] || fail "run ./setup-test.sh first"

# mkBook runs the tools of gw2l_dist: bring them up to date
dune build bin || fail "compilation failed"
mkdir -p "$DIST"
for tool in mkBook mkTex mkNewGw mkUpdImgl mkTweekInd mkPhotoCredits mkIndex; do
  cp -f "_build/default/bin/$tool/$tool.exe" "$DIST/$tool" || fail "no $tool"
done
cp -R gw2l_env/tex gw2l_env/append-annex.sh gw2l_env/Blank.pdf \
  gw2l_env/Gw2LaTeX-env.tex "$DIST" || fail "cannot update $DIST"
COMMIT=$(git rev-parse --short HEAD 2> /dev/null)
[ -z "$(git status --porcelain -uno 2> /dev/null)" ] || COMMIT="$COMMIT (modified)"
echo "$(cat version.txt), commit: $COMMIT" > "$DIST/version.txt"

# test base, from its source
"$GW_BIN/gwc" -bd "$BASES" -f -nowarn -o base-test gw2l_env/base-test.gw \
  > gwc.log 2>&1 || fail "base-test was not created, see gwc.log"

# gwd: the only one on port 2317, and only for the time of the test
killall gwd 2> /dev/null && echo "run-test.sh: a running gwd was stopped"
"$GW_BIN/gwd" -hd "$GW_BIN" -bd "$BASES" -a 127.0.0.1 > gwd.log 2>&1 &
GWD_PID=$!
stop_gwd() {
  # gwd has worker processes, which survive if only their parent is stopped
  kill $GWD_PID $(pgrep -P $GWD_PID) 2> /dev/null
}
trap stop_gwd EXIT
trap 'exit 1' INT TERM
n=0
until curl -s -o /dev/null "http://127.0.0.1:2317/base-test"; do
  n=$((n + 1))
  kill -0 $GWD_PID 2> /dev/null && [ $n -le 20 ] || fail "gwd did not start, see gwd.log"
  sleep 0.5
done

cd "$BASES" || exit 1
./gw2l_dist/mkBook -base base-test -livres ../livres -family test "$@"
