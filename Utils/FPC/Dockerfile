# MARS with Free Pascal on Linux (experimental, see README.md): builds FPC trunk and its Unicode RTL, prepares
# Indy and mORMot 2, builds RoutesHello and HelloDaemon (MARS.Linux.Daemon) and keeps them alone in a small
# image. From the root of the repository:
#
#   docker build -f Utils/FPC/Dockerfile -t mars-fpc-hello .
#   docker run --rm -p 127.0.0.1:8080:8080 mars-fpc-hello
#
# then http://localhost:8080/rest/default/docs (Stoplight Elements), /rest/default/www/ (Swagger UI)
#
# The daemon, in the foreground as Docker wants it (docker stop sends the SIGTERM that stops it):
#
#   docker run --rm -p 127.0.0.1:8080:8080 mars-fpc-hello /app/HelloDaemon --foreground
#
# The test suite (MARSTests.dpr: the exit code is the number of tests not passed; a filter as argument):
#
#   docker build -f Utils/FPC/Dockerfile --target tests -t mars-fpc-tests .
#   docker run --rm mars-fpc-tests
#
# The first build takes a while (FPC is compiled twice); the source commits are the ones tested.
#
# x86_64 or aarch64 (ARM64), the platform of the build: e.g. an image for an ARM NAS, built on an Apple Silicon Mac
#
#   docker buildx build --platform linux/arm64 -f Utils/FPC/Dockerfile -t mars-fpc-hello:arm64 --load .
#
# The base image, from another registry when Docker Hub is not reachable (the CI uses a mirror):
#
#   docker build --build-arg BASE_IMAGE=mirror.gcr.io/library/ubuntu:24.04 -f Utils/FPC/Dockerfile ...

ARG BASE_IMAGE=ubuntu:24.04

# apt-get: up to 3 attempts, 2 minutes apart (the Ubuntu archives answer 404 or a wrong size
# while they sync)

FROM ${BASE_IMAGE} AS build
ARG FPC_COMMIT=aab69ba36123c86fc65cd05c726733fb042f48c7
ARG INDY_COMMIT=dc93ccd6a5ebf70966650a1d1c36fb092e3f6a4b
ARG MORMOT_COMMIT=856cfa42952707fc9ddf8ffc72c7b863608eedee
RUN for i in 1 2 3; do apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
      fp-compiler fp-units-rtl libc6-dev gcc make binutils python3 curl ca-certificates \
      && break; [ $i = 3 ] && exit 1; sleep 120; done \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /src
RUN mkdir fpc Indy mORMot2 \
 && curl -fsSL https://gitlab.com/freepascal.org/fpc/source/-/archive/$FPC_COMMIT/source-$FPC_COMMIT.tar.gz | tar xz --strip-components=1 -C fpc \
 && curl -fsSL https://github.com/IndySockets/Indy/archive/$INDY_COMMIT.tar.gz | tar xz --strip-components=1 -C Indy \
 && curl -fsSL https://github.com/synopse/mORMot2/archive/$MORMOT_COMMIT.tar.gz | tar xz --strip-components=1 -C mORMot2

# FPC trunk with the 3.2.2 of Ubuntu, then its namespaced Unicode RTL and packages
RUN cd fpc && make all > /src/fpc-build.log 2>&1 && make install INSTALL_PREFIX=/opt/fpc >> /src/fpc-build.log 2>&1 \
    || (tail -50 /src/fpc-build.log; exit 1)
# fpcmake (used by make install) and the trunk tools
ENV PATH=/opt/fpc/bin:$PATH
# -tunicodertl needs fpc-unicodertl.cfg, looked for in ../etc next to the compiler (make install does not write it)
RUN mkdir -p /opt/fpc/lib/fpc/etc && printf -- '-dUNICODERTL\n-Municodestrings\n' > /opt/fpc/lib/fpc/etc/fpc-unicodertl.cfg
# the fixes of the packages for the Unicode RTL (README.md, "Building FPC trunk"): System.JSON paths, SQLite, resolve
# (without the CRs a Windows checkout may give the patch)
COPY Utils/FPC/fpc-unicodertl.patch /src/
RUN for i in 1 2 3; do apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends patch \
      && break; [ $i = 3 ] && exit 1; sleep 120; done \
    && rm -rf /var/lib/apt/lists/* \
    && cd fpc && sed 's/\r$//' /src/fpc-unicodertl.patch | patch -p1
RUN cd fpc && PP=$(ls /opt/fpc/lib/fpc/*/ppcx64 /opt/fpc/lib/fpc/*/ppca64 2>/dev/null | head -1) \
 && U="SUB_TARGET=unicodertl FPC_DOTTEDUNITS=1 PP=$PP INSTALL_PREFIX=/opt/fpc" \
 && (make -C rtl clean all $U && make -C rtl install $U \
     && make -C packages all $U OPT=-dUSEWIDESTRING && make -C packages install $U) > /src/unicodertl-build.log 2>&1 \
    || (tail -50 /src/unicodertl-build.log; exit 1)

# libffi: TRttiMethod.Invoke on Linux (Api.Ffi.manager, the resources); a layer of its own keeps the FPC ones cached
RUN for i in 1 2 3; do apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends libffi-dev \
      && break; [ $i = 3 ] && exit 1; sleep 120; done \
    && rm -rf /var/lib/apt/lists/*

# TaurusTLS (OpenSSL 3 for Indy): TLS on the native server, Tests.TaurusTLS; a layer of its own as well
ARG TAURUSTLS_COMMIT=c150981a5b5003568cdd462a3320161c17e4ba62
RUN mkdir /src/TaurusTLS \
 && curl -fsSL https://github.com/TaurusTLS-Developers/TaurusTLS/archive/$TAURUSTLS_COMMIT.tar.gz \
    | tar xz --strip-components=1 -C /src/TaurusTLS --wildcards '*/Source'

WORKDIR /mars
COPY Source Source
COPY ThirdParty/mORMot2/static ThirdParty/mORMot2/static
COPY Utils/FPC Utils/FPC
# more compiler options, e.g. --build-arg FPC_OPTS="-g -gl -dDEBUG" for line numbers and exception texts
ARG FPC_OPTS=
RUN cd Utils/FPC \
 && python3 prepare.py --fpc-src /src/fpc --mormot /src/mORMot2 --indy /src/Indy/Lib --taurustls /src/TaurusTLS \
 && python3 build.py --fpc /opt/fpc RoutesHello.dpr $FPC_OPTS \
 && python3 build.py --fpc /opt/fpc --out out-daemon HelloDaemon.dpr $FPC_OPTS

# the test suite, with line numbers and exception texts; --build-arg TESTS_OPTS=-gh: with heaptrc (see README.md)
FROM build AS tests-build
ARG TESTS_OPTS=
COPY tests tests
RUN cd Utils/FPC && python3 build.py --fpc /opt/fpc MARSTests.dpr -g -gl -dDEBUG $TESTS_OPTS

FROM ${BASE_IMAGE} AS tests
# libssl3t64: Tests.Client.FPHttpTLS (HTTPS with TMARSFPHttpClient)
RUN for i in 1 2 3; do apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends libffi8 libsqlite3-0 libmysqlclient21 libssl3t64 \
      && break; [ $i = 3 ] && exit 1; sleep 120; done \
    && rm -rf /var/lib/apt/lists/*
COPY --from=tests-build /mars/Utils/FPC/out/MARSTests /app/MARSTests
# Tests.SQLdb: the SQLite of Ubuntu (libsqlite3.so, the default name of SQLdb, comes only with libsqlite3-dev)
ENV MARS_SQLITE_LIBRARY=libsqlite3.so.0
# Tests.SQLdb on MariaDB or MySQL: docker run -e MARS_MARIADB_HOST=... (see Tests.SQLdb.pas), else skipped
WORKDIR /app
ENTRYPOINT ["/app/MARSTests"]

FROM ${BASE_IMAGE}
RUN for i in 1 2 3; do apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends libffi8 \
      && break; [ $i = 3 ] && exit 1; sleep 120; done \
    && rm -rf /var/lib/apt/lists/*
COPY --from=build /mars/Utils/FPC/out/RoutesHello /app/RoutesHello
COPY --from=build /mars/Utils/FPC/out-daemon/HelloDaemon /app/HelloDaemon
# Swagger UI at /rest/default/www/ (RootFolder {bin}www of Server.Resources.pas)
COPY www/swagger-ui-3.52.5-dist /app/www
EXPOSE 8080
CMD ["/app/RoutesHello", "8080", "0"]
