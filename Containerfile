# syntax=docker/dockerfile:1.7

# byggsteg - the CI/CD orchestrator written in Guile Scheme

# SPDX-License-Identifier: MIT
# Copyright © Josep Bigorra known as "jjba23" <jjbigorra@gmail.com>
# Copyright © Mu Lei known as "NalaGinrut" <NalaGinrut@gmail.com>

# The server as a self-contained image: the checkout, GNU Artanis and every
# Guile library the project pins, on a minimal Alpine Linux runtime.  Nothing
# in the image comes from a Guix store or from the host it is built on: each
# library is fetched at the release or commit this project pins, verified by
# its SHA-256, and installed into Guile's own site directory.
#
# What a deployment owns is not in the image.  `env.scm', `byggsteg.db' and the
# `prv/' directory Artanis keeps its own SQLite file in live in a state
# directory mounted at `/etc/byggsteg` (see `compose.yaml`) and are linked into
# `/app`, where the server looks for them.  `/app/serve` runs the server with
# `conf/production.conf`; `/app/serve migrate` applies the SQL migrations with
# the image's own mutastructura, and `/app/serve init-db` makes a new database
# and applies them to it.
#
#   maak container-image

FROM docker.io/library/alpine:3.21 AS builder

ARG VERSION=dev

ENV LANG=C.UTF-8 \
    LC_ALL=C.UTF-8 \
    GUILE_SITE=/usr/share/guile/site/3.0 \
    GUILE_CCACHE=/usr/lib/guile/3.0/site-ccache

WORKDIR /src

RUN apk add --no-cache \
        build-base autoconf automake libtool pkgconf gettext-dev patch \
        guile guile-dev guile-readline guile-json guile-gcrypt guile-sqlite3 \
        curl-dev libgcrypt-dev sqlite-dev sqlite nss nspr argon2-libs libltdl \
        linux-headers texinfo bash git tar gzip

# guile-curl: the curl bindings byggsteg's mailer and Artanis use.
ADD https://github.com/spk121/guile-curl/archive/refs/tags/v0.9.tar.gz /tmp/guile-curl.tar.gz
RUN set -eu; \
    echo "d241f27c2a6d2ac768ce1ae64fd27e6854b34ace6ce35ce810fb41a2a7b20ed6  /tmp/guile-curl.tar.gz" \
      | sha256sum -c -; \
    mkdir -p /tmp/guile-curl; \
    tar xzf /tmp/guile-curl.tar.gz -C /tmp/guile-curl --strip-components=1; \
    cd /tmp/guile-curl; \
    autoreconf -fi; \
    ./configure --prefix=/usr; \
    make -j"$(nproc)"; \
    make install; \
    rm -rf /tmp/guile-curl /tmp/guile-curl.tar.gz

# guile-redis: the client Artanis' optional Redis cache is written against.
ADD https://github.com/aconchillo/guile-redis/archive/refs/tags/2.2.0.tar.gz /tmp/guile-redis.tar.gz
RUN set -eu; \
    echo "3e757919508abc7dcd2964adaec32439fb45da62a70f76b1ca235fb9d36130d1  /tmp/guile-redis.tar.gz" \
      | sha256sum -c -; \
    mkdir -p /tmp/guile-redis; \
    tar xzf /tmp/guile-redis.tar.gz -C /tmp/guile-redis --strip-components=1; \
    cd /tmp/guile-redis; \
    autoreconf -fi; \
    ./configure --prefix=/usr; \
    make -j"$(nproc)"; \
    make install; \
    rm -rf /tmp/guile-redis /tmp/guile-redis.tar.gz

# guile-fibers: the scheduler byggsteg's queue worker runs its jobs on.
ADD https://codeberg.org/guile/fibers/archive/v1.4.3.tar.gz /tmp/guile-fibers.tar.gz
COPY packaging/container/guile-fibers-fix-timer-wheel-remove.patch /tmp/
RUN set -eu; \
    echo "fd055e9cee7ec11f7d9a6009e5387c002e99beb9fa9d2da3eab1b4da92b5be91  /tmp/guile-fibers.tar.gz" \
      | sha256sum -c -; \
    mkdir -p /tmp/guile-fibers; \
    tar xzf /tmp/guile-fibers.tar.gz -C /tmp/guile-fibers --strip-components=1; \
    cd /tmp/guile-fibers; \
    patch -p1 < /tmp/guile-fibers-fix-timer-wheel-remove.patch; \
    autoreconf -fi; \
    ./configure --prefix=/usr; \
    make -j"$(nproc)"; \
    make install; \
    rm -rf /tmp/guile-fibers /tmp/guile-fibers.tar.gz \
           /tmp/guile-fibers-fix-timer-wheel-remove.patch

# guile-dbi and its SQLite driver: Artanis' own DB pool is written against
# guile-dbi, and the driver is the one this deployment opens.
ADD https://github.com/opencog/guile-dbi/archive/refs/tags/guile-dbi-3.3.0.tar.gz /tmp/guile-dbi.tar.gz
RUN set -eu; \
    echo "af92ca21240eda178da8528ba8b77dd2245813d1bef524d6015b5f6519df800b  /tmp/guile-dbi.tar.gz" \
      | sha256sum -c -; \
    mkdir -p /tmp/guile-dbi; \
    tar xzf /tmp/guile-dbi.tar.gz -C /tmp/guile-dbi --strip-components=1; \
    cd /tmp/guile-dbi/guile-dbi; \
    autoreconf -fi; \
    ./configure --prefix=/usr; \
    make -j"$(nproc)"; \
    make install; \
    cd /tmp/guile-dbi/guile-dbd-sqlite3; \
    autoreconf -fi; \
    PKG_CONFIG_PATH=/usr/lib/pkgconfig ./configure --prefix=/usr; \
    make -j"$(nproc)"; \
    make install; \
    rm -rf /tmp/guile-dbi /tmp/guile-dbi.tar.gz

# guile-uuid, which no distribution in reach packages.
ADD https://codeberg.org/elb/guile-uuid/archive/v0.9.1.tar.gz /tmp/guile-uuid.tar.gz
RUN set -eu; \
    echo "7f57c9da054177e8e4cb3af5cd6e3bc71fefad589af2f950512935c27935bce6  /tmp/guile-uuid.tar.gz" \
      | sha256sum -c -; \
    mkdir -p /tmp/guile-uuid; \
    tar xzf /tmp/guile-uuid.tar.gz -C /tmp/guile-uuid --strip-components=1; \
    install -d "$GUILE_SITE/uuid"; \
    cp -r /tmp/guile-uuid/uuid/. "$GUILE_SITE/uuid/"; \
    rm -rf /tmp/guile-uuid /tmp/guile-uuid.tar.gz

# The collection's libraries, at the releases `channels.scm' pins.
ADD https://github.com/jjba23/hygguile/archive/refs/tags/v2.10.2.tar.gz /tmp/hygguile.tar.gz
ADD https://github.com/jjba23/kracht/archive/refs/tags/v0.4.9.tar.gz /tmp/kracht.tar.gz
ADD https://github.com/jjba23/scriba/archive/refs/tags/v1.2.1.tar.gz /tmp/scriba.tar.gz
ADD https://github.com/jjba23/bewaking/archive/refs/tags/v3.0.1.tar.gz /tmp/bewaking.tar.gz
RUN set -eu; \
    echo "1b968a5c61abc374f35fbaf9d30eab472f432138839690d35de450393c504b12  /tmp/hygguile.tar.gz" \
      | sha256sum -c -; \
    echo "a00fd051e528effa855d349f84b11a2ff2d24fefd77af93e54f413075e71cf6f  /tmp/kracht.tar.gz" \
      | sha256sum -c -; \
    echo "19ef79c48e5c2ec8d3515dab86335882d297de51aaef06cfbc009182527ee1f8  /tmp/scriba.tar.gz" \
      | sha256sum -c -; \
    echo "875580263c49102819a981c065ce62d84b786472fcd4b92439da8cb5eade9395  /tmp/bewaking.tar.gz" \
      | sha256sum -c -; \
    for lib in hygguile kracht scriba bewaking; do \
      mkdir -p "/tmp/$lib"; \
      tar xzf "/tmp/$lib.tar.gz" -C "/tmp/$lib" --strip-components=1; \
      install -d "$GUILE_SITE/$lib"; \
      cp -r "/tmp/$lib/src/$lib/." "$GUILE_SITE/$lib/"; \
      rm -rf "/tmp/$lib" "/tmp/$lib.tar.gz"; \
    done

# The migration tool the image applies a database's migrations with, at the
# release `channels.scm' pins.
ADD https://github.com/jjba23/mutastructura/archive/refs/tags/v0.9.25.tar.gz /tmp/mutastructura.tar.gz
RUN set -eu; \
    echo "7a8ea5ed00540e2a7f4ac23441697d6320a70cad71f0cd746e1e1654993d0b02  /tmp/mutastructura.tar.gz" \
      | sha256sum -c -; \
    mkdir -p /tmp/mutastructura; \
    tar xzf /tmp/mutastructura.tar.gz -C /tmp/mutastructura --strip-components=1; \
    install -d "$GUILE_SITE/mutastructura"; \
    cp -r /tmp/mutastructura/src/mutastructura/. "$GUILE_SITE/mutastructura/"; \
    install -D -m 0755 /tmp/mutastructura/scripts/mutastructura /usr/bin/mutastructura; \
    sed -i '1s|^#!/usr/bin/env \(.*\)$|#!/bin/\1|' /usr/bin/mutastructura; \
    sed -i 's|share/resources|share/mutastructura/resources|g' /usr/bin/mutastructura; \
    install -d /usr/share/mutastructura/resources; \
    cp -r /tmp/mutastructura/resources/. /usr/share/mutastructura/resources/; \
    rm -rf /tmp/mutastructura /tmp/mutastructura.tar.gz

# maak, the task runner a job's own target asks for.
ADD https://github.com/jjba23/maak/archive/refs/tags/v1.6.6.tar.gz /tmp/maak.tar.gz
RUN set -eu; \
    echo "58e9b1f595a815347edbc31d18cd7b5593fe3fec60bf34f94e2b1ab340b743fc  /tmp/maak.tar.gz" \
      | sha256sum -c -; \
    mkdir -p /tmp/maak; \
    tar xzf /tmp/maak.tar.gz -C /tmp/maak --strip-components=1; \
    install -d "$GUILE_SITE/maak"; \
    cp -r /tmp/maak/src/maak/. "$GUILE_SITE/maak/"; \
    install -D -m 0755 /tmp/maak/scripts/maak /usr/bin/maak; \
    install -d /usr/share/resources; \
    install -m 0644 /tmp/maak/resources/help.txt /usr/share/resources/help.txt; \
    rm -rf /tmp/maak /tmp/maak.tar.gz

# The pure Scheme modules the loop above installed, compiled where Guile
# looks for them.
RUN set -eu; \
    for lib in uuid hygguile kracht scriba bewaking maak mutastructura; do \
      cd "$GUILE_SITE"; \
      find "$lib" -name '*.scm' | while read -r file; do \
        mkdir -p "$GUILE_CCACHE/$(dirname "$file")"; \
        guild compile -L "$GUILE_SITE" \
          -o "$GUILE_CCACHE/${file%.scm}.go" "$GUILE_SITE/$file"; \
      done; \
    done

# GNU Artanis, at the commit the project pins (the mirror of the Savannah
# repository; `channels.scm' carries the same commit).  Three lines are
# changed in it for the Alpine runtime:
#
#   - the NSS and Argon2 FFI bindings name the libraries by the path the image
#     installs them at;
#   - `(artanis security nss)' binds the NSPR library by that path too.
#
# And the patch beside this file, which `manifest.scm' has no counterpart for:
# the driver in this image is guile-dbi 3.3.0, whose SQLite driver calls a
# fetched row "symbol loaded" rather than "row fetched" and an empty result
# "missing stmt", so `(artanis db)' would otherwise throw on every read.
#
# `ACLOCAL_PATH' adds gettext's m4 directory, where Alpine installs the
# `AC_LIB_LINKFLAGS_FROM_LIBS' macro guile.m4 asks for.  `.tarball-version' is
# what `git-version-gen' reads outside a git checkout.
ADD https://github.com/NalaGinrut/artanis/archive/4d78283306e7e276f9ab0e1bf65b84e5a1a0a81e.tar.gz /tmp/artanis.tar.gz
COPY packaging/container/artanis-db-rows-from-guile-dbi-3.patch /tmp/
RUN set -eu; \
    echo "c4df71127d089105152990f18b9c99b2fcfa4ffbf0bd1b128b9a79b6bb6fd26e  /tmp/artanis.tar.gz" \
      | sha256sum -c -; \
    mkdir -p /tmp/artanis; \
    tar xzf /tmp/artanis.tar.gz -C /tmp/artanis --strip-components=1; \
    cd /tmp/artanis; \
    patch -p1 < /tmp/artanis-db-rows-from-guile-dbi-3.patch; \
    echo "1.3.0" > .tarball-version; \
    sed -i 's|(ffi-binding "libnss3"|(ffi-binding "/usr/lib/libnss3.so"|' \
      artanis/security/nss.scm; \
    sed -i 's|(ffi-binding "libssl3"|(ffi-binding "/usr/lib/libssl3.so"|' \
      artanis/security/nss.scm; \
    sed -i 's|(ffi-binding "libnspr4"|(ffi-binding "/usr/lib/libnspr4.so"|' \
      artanis/security/nss.scm; \
    sed -i 's|(ffi-binding "libargon2"|(ffi-binding "/usr/lib/libargon2.so.1"|' \
      artanis/security/passwd.scm; \
    sed -i 's#script -e -c "\(.*\)" -f \$(AELOG) > /dev/null#\1#' Makefile.in; \
    cp /usr/share/automake-1.17/config.sub /usr/share/automake-1.17/config.guess \
      build-aux/; \
    ACLOCAL_PATH=/usr/share/aclocal ./autogen.sh; \
    ./configure --prefix=/usr; \
    make -j"$(nproc)"; \
    make install; \
    rm -rf /tmp/artanis /tmp/artanis.tar.gz \
           /tmp/artanis-db-rows-from-guile-dbi-3.patch

# GNU time, for the usage line a job's log measures.
ADD https://ftp.gnu.org/gnu/time/time-1.9.tar.gz /tmp/time.tar.gz
RUN set -eu; \
    echo "fbacf0c81e62429df3e33bda4cee38756604f18e01d977338e23306a3e3b521e  /tmp/time.tar.gz" \
      | sha256sum -c -; \
    mkdir -p /tmp/time; \
    tar xzf /tmp/time.tar.gz -C /tmp/time --strip-components=1; \
    cd /tmp/time; \
    ./configure --prefix=/usr; \
    make -j"$(nproc)"; \
    make install; \
    rm -rf /tmp/time /tmp/time.tar.gz

# ----------------------------------------------------------------------
# Runtime
# ----------------------------------------------------------------------

FROM docker.io/library/alpine:3.21 AS runtime

ARG VERSION=dev

ENV LANG=C.UTF-8 \
    LC_ALL=C.UTF-8 \
    HOME=/tmp \
    BYGGSTEG_ENV=/etc/byggsteg/env.scm \
    BYGGSTEG_DB=/etc/byggsteg/byggsteg.db \
    GUILE_LOAD_PATH=/usr/share/guile/site/3.0 \
    GUILE_LOAD_COMPILED_PATH=/usr/lib/guile/3.0/site-ccache:/usr/share/guile/site/3.0 \
    GUILE_EXTENSIONS_PATH=/usr/lib/guile/3.0/extensions \
    GUILE_DBD_PATH=/usr/lib

LABEL org.opencontainers.image.title="byggsteg" \
      org.opencontainers.image.description="The CI/CD orchestrator written in Guile Scheme" \
      org.opencontainers.image.url="https://codeberg.org/jjba23/byggsteg" \
      org.opencontainers.image.licenses="MIT" \
      org.opencontainers.image.version="${VERSION}"

# `--no-chown' keeps apk from asking the build runner's user namespace for
# ownerships it does not map (Alpine's linux-pam ships a file owned by the
# shadow group); the files stay root's, which is what the image wants.
# `podman' is the runtime a nested job's containers are started by (podman in
# podman), and `sudo' is what `BYGGSTEG_CONTAINER_USER' runs it through: a
# deployment that names an unprivileged build account on a daemon that is root
# needs both.
RUN apk add --no-cache --no-chown \
        guile guile-readline guile-json guile-gcrypt guile-sqlite3 \
        libcurl libgcrypt sqlite-libs nss nspr argon2-libs libltdl \
        bash coreutils ca-certificates git podman sudo \
        sqlite tar gzip make tzdata

COPY --from=builder /usr/share/guile/site /usr/share/guile/site
COPY --from=builder /usr/lib/guile /usr/lib/guile
COPY --from=builder /usr/lib/libguile-dbi.so* /usr/lib/
COPY --from=builder /usr/lib/libguile-dbd-sqlite3.so* /usr/lib/
COPY --from=builder /usr/bin/art /usr/bin/art
COPY --from=builder /usr/bin/mutastructura /usr/bin/mutastructura
COPY --from=builder /usr/bin/maak /usr/bin/maak
# The base image's `/usr/bin/time` is a busybox symlink.  Copying GNU time over
# it follows the link on BuildKit and replaces `/bin/busybox`, which leaves
# every later `RUN` -- and the image's `/bin/sh` -- as GNU time.  The link goes
# first, so the copy has a name of its own to write.
RUN rm -f /usr/bin/time
COPY --from=builder /usr/bin/time /usr/bin/time
COPY --from=builder /usr/share/resources /usr/share/resources
COPY --from=builder /usr/share/mutastructura /usr/share/mutastructura
COPY --from=builder /etc/artanis /etc/artanis
# No `ldconfig` here: musl reads no linker cache, and the SONAME links libtool
# made beside the libraries are copied with them.

WORKDIR /app

COPY . /app
COPY packaging/container/serve /app/serve

# The state a deployment owns is linked into the checkout where the server
# looks for it: `env.scm' is loaded from the toplevel, `byggsteg.db' is the
# database conf/production.conf names, and Artanis keeps its own SQLite file
# under `prv/'.  The links dangle until the state directory is mounted.
RUN set -eu; \
    chmod 0755 /app/serve; \
    ln -s /etc/byggsteg/env.scm /app/env.scm; \
    ln -s /etc/byggsteg/byggsteg.db /app/byggsteg.db; \
    rm -rf /app/prv; \
    ln -s /etc/byggsteg/prv /app/prv; \
    touch /.byggsteg-container

EXPOSE 50002

ENTRYPOINT ["/app/serve"]
