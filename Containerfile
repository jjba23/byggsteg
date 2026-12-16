# byggsteg's own container image.

# The image is the release and nothing else: the checkout at the commit that is
# checked out, a `/bin` of symlinks into the profile of `manifest.container.scm',
# `/app/.guix-env` naming that profile's load paths and `/app/serve` starting
# the server in them.  It is a couple of megabytes, and `maak container-image'
# builds it in seconds.
#
# The profile is not in the image.  A closure of this project is a gigabyte and
# a half, the image that carried one took minutes to build and a copy of every
# store path, and the machine that runs the container is the machine whose Guix
# store built the profile anyway -- so the store is mounted read-only at
# `/gnu/store` (`compose.yaml` does it) and the image names the profile through
# `.guix-env`.  A machine without that store needs the profile realised:
#
#   guix time-machine -C channels.scm -- shell -m manifest.container.scm
#
# What a deployment owns is not in the image either: `env.scm`, `byggsteg.db`
# and `prv/` are mounted at `/etc/byggsteg`, and the image points the server at
# the first two with BYGGSTEG_ENV and BYGGSTEG_DB.
#
# `guix pack -f docker` cannot pack this manifest (its profile holds two Guile
# versions, one of them propagated by mutastructura, and it would copy the
# store either way), which is why the root file system is exported by
# `maak container-image' and this file only adds it:
#
#   maak container-image
FROM scratch
ADD byggsteg-image.tar /
ENV BYGGSTEG_ENV=/etc/byggsteg/env.scm \
    BYGGSTEG_DB=/etc/byggsteg/byggsteg.db \
    HOME=/tmp \
    LANG=C.UTF-8 \
    LC_CTYPE=C.UTF-8
WORKDIR /app
EXPOSE 50002
ENTRYPOINT ["/app/serve"]
