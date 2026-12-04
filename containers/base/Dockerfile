# Two targets, published as two tags of ghcr.io/biodt/shiny-base:
#   runtime -> :runtime  R, R packages and the docker CLI; what the app image (../../Dockerfile) builds on.
#   ci      -> :latest   runtime plus Node.js and the Cypress libraries that rhino-test.yml needs.

FROM docker.io/docker:27.5.1-cli AS docker-cli

# Keep the R version equal to "R"."Version" in renv.lock: the locked package binaries
# (Posit Package Manager, Ubuntu 24.04) are built for it, and terra no longer compiles
# against the older GDAL of Ubuntu 22.04, which rocker/r-ver 4.4 uses.
FROM docker.io/rocker/r-ver:4.6.1 AS runtime

ENV DEBIAN_FRONTEND=noninteractive

# System libraries the locked R packages need, per Posit Package Manager's sysreqs for
# Ubuntu 24.04; its binaries link against them (fs -> libuv, s2 -> abseil).
RUN apt-get update -qy && \
    apt-get install -qy \
        curl \
        gdal-bin \
        gdal-data \
        git \
        libabsl-dev \
        libcurl4-openssl-dev \
        libgdal-dev \
        libgeos-dev \
        libicu-dev \
        libpng-dev \
        libproj-dev \
        libsqlite3-dev \
        libssl-dev \
        libudunits2-dev \
        libuv1-dev \
        libx11-dev \
        libxml2-dev \
        libxt6 \
        make \
        pandoc \
        zlib1g-dev \
        && \
    apt-get clean && \
    rm -rf /var/lib/apt/lists/*

# R packages
RUN Rscript -e 'install.packages("remotes")' && \
    Rscript -e 'remotes::install_version("renv", version = "1.0.7")'

# renv installs full copies into the site library, so its download and package cache
# is a duplicate; removing it in the same layer keeps ~850 MB out of the image.
COPY renv.lock /biodt/renv.lock
RUN cd /biodt && \
    Rscript -e 'renv::restore()' && \
    rm -rf /root/.cache/R /tmp/Rtmp*

# Docker CLI only: the Honeybee and Disease Outbreaks pDTs start model containers through
# the host's /var/run/docker.sock and never need a daemon in this image.
# The binary is statically linked, so the Alpine-based source image is fine.
COPY --from=docker-cli /usr/local/bin/docker /usr/local/bin/docker

ENTRYPOINT ["bash"]

FROM runtime AS ci

# Dependencies for Cypress, plus xz-utils to unpack the Node.js archive
RUN apt-get update -qy && \
    apt-get install -qy \
        libgtk2.0-0t64 \
        libgtk-3-0t64 \
        libgbm-dev \
        libnotify-dev \
        libnss3 \
        libxss1 \
        libasound2t64 \
        libxtst6 \
        xauth \
        xvfb \
        xz-utils \
        && \
    apt-get clean && \
    rm -rf /var/lib/apt/lists/*

# Node (rhino::build_js and Cypress)
ARG NODE_VERSION=22.11.0
RUN mkdir -p /opt && \
    cd /opt && \
    curl -O https://nodejs.org/dist/v$NODE_VERSION/node-v$NODE_VERSION-linux-x64.tar.xz && \
    curl -O https://nodejs.org/dist/v$NODE_VERSION/SHASUMS256.txt && \
    sha256sum -c SHASUMS256.txt --ignore-missing && \
    tar xf node-v$NODE_VERSION-linux-x64.tar.xz && \
    rm node-v$NODE_VERSION-linux-x64.tar.xz SHASUMS256.txt && \
    ln -s node-v$NODE_VERSION-linux-x64 node
ENV PATH=/opt/node/bin:$PATH

