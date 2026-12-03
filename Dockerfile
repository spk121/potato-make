# A container with Guile 3.0 and Potato Make installed.  It starts a
# Guile REPL in /work.
#
#   docker build -t potato-make .
#   docker run -it --rm -v "$PWD:/work" potato-make
#
# or, to run a build script in the current directory, as yourself, so
# that the files it writes are yours:
#
#   docker run --rm --user "$(id -u):$(id -g)" -v "$PWD:/work" \
#     potato-make guile -s makefile.scm
#
# The image has no compilers in it.  To build a real project, start
# your own image from this one and add the tools that your build
# script runs.

FROM ubuntu:24.04 AS build
ENV DEBIAN_FRONTEND=noninteractive
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      autoconf automake make pkg-config texinfo \
      guile-3.0 guile-3.0-dev \
 && rm -rf /var/lib/apt/lists/*
WORKDIR /src
COPY . .
# With the prefix and the library directory of Guile itself, the
# modules and their compiled files go in the Guile installation's own
# site directories, so the installed Guile finds them with no load
# path settings.  (On Debian and Ubuntu, the library directory is not
# $prefix/lib.)
RUN autoreconf -vif \
 && ./configure --prefix=/usr \
      --libdir="$(pkg-config --variable=libdir guile-3.0)" \
 && make \
 && make check \
 && make install DESTDIR=/stage

FROM ubuntu:24.04
RUN apt-get update \
 && apt-get install -y --no-install-recommends guile-3.0 \
 && rm -rf /var/lib/apt/lists/*
COPY --from=build /stage/ /
# No compiling of users' scripts: the cache is lost with the container.
ENV LANG=C.UTF-8 GUILE_AUTO_COMPILE=0
WORKDIR /work
CMD ["guile"]
