# byggsteg's own container image.

# The image is the release and its environment: the checkout at the commit
# that is checked out, the closure of `manifest.container.scm` in `/gnu/store`,
# a `/bin` of symlinks into the profile, `/opt/byggsteg` pointing at it and
# `/app/serve` starting the server with the profile's load paths set on the
# image itself.  `maak container-image` builds it and needs no Guix at run time
# -- the closure is inside the image, so the host keeps nothing for it.
#
# What a deployment owns is not in the image: `env.scm`, `byggsteg.db` and the
# `prv/` directory Artanis keeps its own SQLite file in are mounted at
# `/etc/byggsteg` (see `compose.yaml`), and the image points the server at
# them with BYGGSTEG_ENV and BYGGSTEG_DB.  Everything else under
# `/etc/byggsteg` -- the clones the jobs run in and the artifacts they collect
# -- is the deployment's too.
#
# `maak container-image` exports the root file system as `byggsteg-image.tar`,
# and this file layers the image's configuration over it:
#
#   maak container-image
FROM scratch
ADD byggsteg-image.tar /
ENV BYGGSTEG_ENV=/etc/byggsteg/env.scm \
    BYGGSTEG_DB=/etc/byggsteg/byggsteg.db \
    HOME=/tmp \
    LANG=C.UTF-8 \
    LC_CTYPE=C.UTF-8 \
    PATH=/opt/byggsteg/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin \
    GUILE_LOAD_PATH=/opt/byggsteg/share/guile/site/3.0 \
    GUILE_LOAD_COMPILED_PATH=/opt/byggsteg/lib/guile/3.0/site-ccache:/opt/byggsteg/share/guile/site/3.0 \
    GUILE_EXTENSIONS_PATH=/opt/byggsteg/lib/guile/3.0/extensions \
    GUILE_DBD_PATH=/opt/byggsteg/lib \
    GUIX_LOCPATH=/opt/byggsteg/lib/locale \
    GIT_EXEC_PATH=/opt/byggsteg/libexec/git-core
WORKDIR /app
VOLUME ["/etc/byggsteg"]
EXPOSE 50002
ENTRYPOINT ["/app/serve"]
