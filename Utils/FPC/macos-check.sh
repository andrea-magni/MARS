#!/bin/bash
# MARS with Free Pascal natively on macOS (Apple Silicon): FPC trunk and its Unicode RTL, then the test suite
# and the sample server of this clone. The same steps as Dockerfile (see README.md). Work folder ~/mars-fpc: FPC is
# built once there, later runs only rebuild MARS.
#   bash Utils/FPC/macos-check.sh            all the tests
#   bash Utils/FPC/macos-check.sh Cache      only the tests matching (argument of MARSTests)
# Needs: the Xcode command line tools (xcode-select --install), FPC 3.2.x to bootstrap and OpenSSL 3 (its static
# libraries, for TaurusTLS): brew install fpc openssl@3
set -o pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"; MARS="$(cd "$HERE/../.." && pwd)"
W=$HOME/mars-fpc; FPC=$W/fpc-trunk; SRC=$W/src
FPC_COMMIT=aab69ba36123c86fc65cd05c726733fb042f48c7
INDY_COMMIT=dc93ccd6a5ebf70966650a1d1c36fb092e3f6a4b
MORMOT_COMMIT=856cfa42952707fc9ddf8ffc72c7b863608eedee
TAURUSTLS_COMMIT=c150981a5b5003568cdd462a3320161c17e4ba62
fail() { echo "FAILED: $*"; exit 1; }
command -v xcrun >/dev/null || fail "no Xcode command line tools: xcode-select --install"
command -v fpc >/dev/null || fail "no FPC 3.2.2 to bootstrap: brew install fpc"
SDK=$(xcrun --show-sdk-path)
echo "== $(sw_vers -productName) $(sw_vers -productVersion), $(uname -m), bootstrap FPC $(fpc -iV), SDK $SDK"
mkdir -p $SRC
get() { # folder url
  [ -d "$SRC/$1" ] && return
  echo "== download $1"
  mkdir -p "$SRC/$1.tmp" && curl -fsSL "$2" | tar xz --strip-components=1 -C "$SRC/$1.tmp" && mv "$SRC/$1.tmp" "$SRC/$1" \
    || fail "download of $1"
}
FPC_URL=https://gitlab.com/freepascal.org/fpc/source/-/archive/$FPC_COMMIT/source-$FPC_COMMIT.tar.gz
get fpc $FPC_URL
get Indy https://github.com/IndySockets/Indy/archive/$INDY_COMMIT.tar.gz
get mORMot2 https://github.com/synopse/mORMot2/archive/$MORMOT_COMMIT.tar.gz
get TaurusTLS https://github.com/TaurusTLS-Developers/TaurusTLS/archive/$TAURUSTLS_COMMIT.tar.gz

if [ ! -f $W/fpc.ok ]; then
  echo "== FPC trunk (a few minutes; log $W/fpc-build.log)"
  # trunk wants 3.2.2 to start from; 3.2.4 (Homebrew today) is its bug fix release
  case "$(fpc -iV)" in 3.2.2) OVERRIDE= ;; *) OVERRIDE=OVERRIDEVERSIONCHECK=1 ;; esac
  (cd $SRC/fpc && make all OPT="-XR$SDK" $OVERRIDE && make install INSTALL_PREFIX=$FPC OPT="-XR$SDK") > $W/fpc-build.log 2>&1 \
    || { tail -40 $W/fpc-build.log; fail "FPC trunk"; }
  touch $W/fpc.ok
fi
export PATH=$FPC/bin:$PATH
PP=$(ls $FPC/lib/fpc/*/ppca64 2>/dev/null | head -1)
[ -x "$PP" ] || fail "ppca64 not found in $FPC"
# -tunicodertl reads fpc-unicodertl.cfg in ../etc next to the compiler
mkdir -p $FPC/lib/fpc/etc && printf -- '-dUNICODERTL\n-Municodestrings\n' > $FPC/lib/fpc/etc/fpc-unicodertl.cfg
# unicodertl.ok holds the checksum of the patch the Unicode RTL and packages were built with: when the patch changes,
# the FPC sources again (a tarball: no way back to the original files), the patch, the RTL and the packages again
SUM=$(shasum "$HERE/fpc-unicodertl.patch" | cut -d' ' -f1)
FRESH=
if [ -f $W/unicodertl.ok ] && [ "$(cat $W/unicodertl.ok)" != "$SUM" ]; then
  echo "== fpc-unicodertl.patch changed: the Unicode RTL and packages again"
  rm -rf $SRC/fpc $W/unicodertl.ok $W/rtl.ok $W/packages.ok
  get fpc $FPC_URL
  FRESH=1
fi
if [ ! -f $W/unicodertl.ok ]; then
  echo "== Unicode RTL and packages (a few minutes; log $W/unicodertl-build.log)"
  # -N: the parts already applied by an earlier run are skipped; the check below says if the patch is all there
  sed 's/\r$//' "$HERE/fpc-unicodertl.patch" | (cd $SRC/fpc && patch -p1 -N -r - > /dev/null)
  grep -q "^LNFOGDBUNIT=System.LineInfo.Gdb" $SRC/fpc/rtl/darwin/Makefile || fail "fpc-unicodertl.patch"
  grep -q "indirect result register" $SRC/fpc/packages/libffi/src/ffi.manager.pp || fail "fpc-unicodertl.patch (ffi.manager)"
  U="SUB_TARGET=unicodertl FPC_DOTTEDUNITS=1 PP=$PP INSTALL_PREFIX=$FPC"
  # the RTL already installed by an earlier run (System.SysUtils is there): not again
  [ -z "$FRESH" ] && [ -f $(dirname $PP)/units/aarch64-darwin-unicodertl/rtl/System.SysUtils.ppu ] && touch $W/rtl.ok
  if [ ! -f $W/rtl.ok ]; then
    (cd $SRC/fpc && make -C rtl clean all $U OPT="-XR$SDK" && make -C rtl install $U OPT="-XR$SDK") \
      > $W/unicodertl-build.log 2>&1 || { tail -40 $W/unicodertl-build.log; fail "Unicode RTL"; }
    touch $W/rtl.ok
  fi
  # fpmake of the packages starts from fpmkunit, built against the plain RTL in the sources (make all builds it
  # the first time; fresh sources have none)
  if [ ! -f $SRC/fpc/rtl/units/aarch64-darwin/system.ppu ]; then
    (cd $SRC/fpc && make -C rtl all FPC=$PP OPT="-XR$SDK") >> $W/unicodertl-build.log 2>&1 \
      || { tail -40 $W/unicodertl-build.log; fail "RTL for fpmake"; }
  fi
  # packages already built by an earlier run: vcl-compat (the last MARS needs) has its units
  if [ ! -f $W/packages.ok ] && [ ! -d $SRC/fpc/packages/vcl-compat/units/aarch64-darwin-unicodertl ]; then
    (cd $SRC/fpc && make -C packages all $U OPT="-dUSEWIDESTRING -XR$SDK") \
      >> $W/unicodertl-build.log 2>&1 || { tail -40 $W/unicodertl-build.log; fail "Unicode packages"; }
  fi
  touch $W/packages.ok
  # make install of the packages stops at the first that fails (cocoaint, not needed): copy the units as it does
  UD=$(dirname $PP)/units/aarch64-darwin-unicodertl
  for D in $SRC/fpc/packages/*/units/aarch64-darwin-unicodertl; do
    P=$(basename "$(dirname "$(dirname "$D")")"); mkdir -p $UD/$P && cp -R "$D"/. $UD/$P/
  done
  [ -f $UD/fcl-db/Data.Db.ppu ] || [ -n "$(ls $UD/fcl-db/*.ppu 2>/dev/null)" ] || fail "packages not installed in $UD"
  echo "$SUM" > $W/unicodertl.ok
fi

# TaurusTLS links OpenSSL statically under FPC on macOS (TaurusTLSLinkDefines.inc): libssl.a, libcrypto.a of Homebrew
OSSL=$(brew --prefix openssl@3 2>/dev/null)/lib
[ -f "$OSSL/libssl.a" ] || fail "no libssl.a of OpenSSL 3: brew install openssl@3"
echo "== MARS (log $W/mars-build.log)"
cd "$HERE"
{ python3 prepare.py --fpc-src $SRC/fpc --mormot $SRC/mORMot2 --indy $SRC/Indy/Lib --taurustls $SRC/TaurusTLS \
  && python3 build.py --fpc $FPC --out out-sample RoutesHello.dpr -Fl$OSSL \
  && python3 build.py --fpc $FPC MARSTests.dpr -g -gl -dDEBUG -Fl$OSSL; } > $W/mars-build.log 2>&1 \
  || { grep -E "Error|Fatal|error" $W/mars-build.log | head -30; tail -15 $W/mars-build.log; fail "MARS build"; }

# OpenSSL 3 of Homebrew (brew install openssl@3) for the TLS tests, if there
for L in /opt/homebrew/opt/openssl@3/lib /usr/local/opt/openssl@3/lib; do
  [ -d $L ] && export DYLD_FALLBACK_LIBRARY_PATH=$L${DYLD_FALLBACK_LIBRARY_PATH:+:$DYLD_FALLBACK_LIBRARY_PATH} && break
done
echo "== test suite (log $HERE/out/tests.log)"
cd "$HERE/out"
# verbose: RUN before each test (flushed), so a crash shows which test it was
MARS_TESTS_VERBOSE=1 MARS_SQLITE_LIBRARY=/usr/lib/libsqlite3.dylib ./MARSTests "$@" < /dev/null > "$HERE/out/tests.log" 2>&1
CODE=$?
echo "exit code: $CODE"
[ $CODE -ge 128 ] && { echo "crashed in:"; grep "^RUN" "$HERE/out/tests.log" | tail -1; tail -5 "$HERE/out/tests.log"; }
grep -E "^(FAIL|ERROR|NOTE|SLOW)|tests:" "$HERE/out/tests.log" | grep -v "SQLdb tests skipped" | head -60

echo "== sample server"
cd "$HERE/out-sample" && cp -R "$MARS/www/swagger-ui-3.52.5-dist" www
PORT=18080; ./RoutesHello $PORT 0 > sample.log 2>&1 & PID=$!
BASE=http://127.0.0.1:$PORT/rest/default
for i in $(seq 30); do curl -s -o /dev/null $BASE/ping && break; sleep 1; done
FAILED=$CODE
for P in ping 'hello/Ada?tag=x' helloworld helloworld/compiler openapi docs www/index.html; do
  HTTP=$(curl -s -o /dev/null -w '%{http_code}' "$BASE/$P")
  echo "$HTTP /rest/default/$P"
  [ "$HTTP" = 200 ] || FAILED=1
done
kill $PID 2>/dev/null
[ "$FAILED" = 0 ] && echo "== all passed" || fail "see above"
