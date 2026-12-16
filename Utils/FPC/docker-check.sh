#!/bin/sh
# MARS with Free Pascal from a clean clone, in Docker (see README.md): clones the repository, builds the two images
# of Dockerfile (the sample and the test suite), runs the test suite, calls the sample over HTTP and starts and stops
# the daemon (MARS.Linux.Daemon), in the foreground and detached.
#
#   sh docker-check.sh [branch] [repository]
#   sh docker-check.sh --here      (the repository the current folder is the root of: the CI, .github/workflows/fpc.yml)
#
# The SQLdb tests on MariaDB too: set MARS_MARIADB_HOST, _PORT, _DATABASE, _USER, _PASSWORD (see tests/Tests.SQLdb.pas)
# and, for a database in a container, MARS_TESTS_NETWORK (its Docker network) or host.docker.internal as the host.
# The base image from another registry than Docker Hub: MARS_BASE_IMAGE (i.e. mirror.gcr.io/library/ubuntu:24.04).
# Needs git, docker and curl. The first build takes a while (FPC trunk is compiled twice). Exit code 0: all passed.
set -eu
PORT=18080
WORK=$(mktemp -d)
trap 'docker rm -f mars-fpc-check mars-fpc-daemon >/dev/null 2>&1 || true; rm -rf "$WORK"' EXIT

if [ "${1:-}" != --here ]; then
  BRANCH=${1:-develop}
  REPO=${2:-https://github.com/andrea-magni/MARS.git}
  git clone --quiet --depth 1 --branch "$BRANCH" "$REPO" "$WORK/MARS"
  cd "$WORK/MARS"
fi
echo "== $(git log --oneline -1)"

docker build ${MARS_BASE_IMAGE:+--build-arg BASE_IMAGE=$MARS_BASE_IMAGE} -f Utils/FPC/Dockerfile -t mars-fpc-hello .
docker build ${MARS_BASE_IMAGE:+--build-arg BASE_IMAGE=$MARS_BASE_IMAGE} -f Utils/FPC/Dockerfile --target tests -t mars-fpc-tests .

echo "== test suite"
docker run --rm ${MARS_TESTS_NETWORK:+--network "$MARS_TESTS_NETWORK"} -e MARS_MARIADB_HOST -e MARS_MARIADB_PORT \
  -e MARS_MARIADB_DATABASE -e MARS_MARIADB_USER -e MARS_MARIADB_PASSWORD mars-fpc-tests

echo "== sample server"
docker run -d --name mars-fpc-check -p 127.0.0.1:$PORT:8080 mars-fpc-hello >/dev/null
BASE=http://127.0.0.1:$PORT/rest/default
i=0
until curl -s -o /dev/null "$BASE/ping"; do
  i=$((i + 1))
  [ $i -lt 30 ] || { echo "the sample server does not answer"; docker logs mars-fpc-check; exit 1; }
  sleep 1
done
FAILED=0
for P in ping 'hello/Ada?tag=x' helloworld helloworld/compiler openapi docs www/index.html; do
  CODE=$(curl -s -o /dev/null -w '%{http_code}' "$BASE/$P")
  echo "$CODE /rest/default/$P"
  [ "$CODE" = 200 ] || FAILED=1
done
[ "$(curl -s "$BASE/ping")" = pong ] || { echo "ping: not pong"; FAILED=1; }

echo "== daemon, foreground"
docker run -d --name mars-fpc-daemon -p 127.0.0.1:$((PORT + 1)):8080 mars-fpc-hello /app/HelloDaemon --foreground >/dev/null
i=0
until curl -s -o /dev/null "http://127.0.0.1:$((PORT + 1))/rest/default/helloworld"; do
  i=$((i + 1))
  [ $i -lt 30 ] || break
  sleep 1
done
CODE=$(curl -s -o /dev/null -w '%{http_code}' "http://127.0.0.1:$((PORT + 1))/rest/default/helloworld")
echo "$CODE /rest/default/helloworld"
[ "$CODE" = 200 ] || FAILED=1
docker stop mars-fpc-daemon >/dev/null
docker logs mars-fpc-daemon
docker logs mars-fpc-daemon | grep -q 'Stopping (SIGTERM)' || { echo "daemon: not stopped by SIGTERM"; FAILED=1; }

echo "== daemon, detached"
LOG=$(docker run --rm mars-fpc-hello sh -c '/app/HelloDaemon; sleep 2;
  kill $(sed -n "s/.*Forked process id //p" /app/HelloDaemon.log); sleep 2; cat /app/HelloDaemon.log')
echo "$LOG"
echo "$LOG" | grep -q 'Stopping (SIGTERM)' || { echo "daemon: not stopped by SIGTERM"; FAILED=1; }
[ $FAILED = 0 ] && echo "== all passed" || echo "== FAILED"
exit $FAILED
