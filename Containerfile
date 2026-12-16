# byggsteg's own container image.

# The image is two things: the pinned Guix environment (`channels.scm` and
# `manifest.scm`) and the checkout, with `/app/serve` starting the server in
# that environment.
#
# What a deployment owns is not in it.  `env.scm`, `byggsteg.db` and the `prv/`
# directory Artanis keeps its own SQLite file in are mounted at `/etc/byggsteg`
# (see `compose.yaml`), and the image is pointed at them by `BYGGSTEG_ENV` and
# `BYGGSTEG_DB`; `/app/prv` is a symlink into that directory, which is where
# Artanis opens `byggsteg.sqlite3` from.  The clone and artifact directories
# are the defaults under the same mount.
#
# The root file system is not something a container builder can assemble here.
# `guix pack -f docker' refuses this manifest -- its profile holds two Guile
# versions, one of them propagated by mutastructura -- and compiling a channel's
# closure inside a build is an hour of work.  So `maak container-image' exports
# it from the environment every other task already runs in, as
# `byggsteg-rootfs.tar`, and this file lays the image's configuration over it:
#
#   maak container-image
#
# With no export in the build context, `podman build' has nothing to add and
# says so.
FROM scratch
ADD byggsteg-rootfs.tar /
ENV BYGGSTEG_ENV=/etc/byggsteg/env.scm \
    BYGGSTEG_DB=/etc/byggsteg/byggsteg.db \
    HOME=/tmp \
    LANG=C.UTF-8 \
    LC_CTYPE=C.UTF-8
WORKDIR /app
EXPOSE 50002
ENTRYPOINT ["/app/serve"]
