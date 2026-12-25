# The slim runtime tag of the base image (containers/base/Dockerfile, target "runtime").
# Override to test against a locally built base: --build-arg BASE_IMAGE=<image>.
ARG BASE_IMAGE=ghcr.io/biodt/shiny-base:runtime

# Build stage: compilers, Boost and Python headers stay here; only the built model,
# the uc-grassland checkout and its virtualenv are copied into the final image.
# Both stages share BASE_IMAGE, so the C++ and Python runtimes match.
FROM ${BASE_IMAGE} AS grassland-build

ARG UC_GRASSLAND_REPO=https://github.com/BioDT/uc-grassland.git
ARG UC_GRASSLAND_REF=main
ARG UC_GRASSLAND_MODEL_REPO=https://github.com/BioDT/uc-grassland-model.git
# Branch, tag or commit. Pinned, because the app depends on the model's input layout and
# configuration keys (app/logic/grassland/model_setup.R); check those when updating it.
# c99a085 is main as of 2026-12-22 (v0.2 plus fixes).
ARG UC_GRASSLAND_MODEL_REF=c99a085f32f453cf2002850eda61d8412e208720
# copernicus weather package with the fast ERA5-Land time-series source
# (BioDT/general-copernicus-weather-data#5); switch to "main" once that PR is merged.
ARG UC_COPERNICUS_REPO=https://github.com/BioDT/general-copernicus-weather-data.git
ARG UC_COPERNICUS_REF=era5-land-timeseries

ENV UC_GRASSLAND_DIR=/opt/uc-grassland
ENV UC_GRASSLAND_MODEL_DIR=/opt/uc-grassland-model
ENV UC_GRASSLAND_VENV=/opt/uc-grassland-venv

RUN apt-get update -qy && \
    apt-get install -qy \
        build-essential \
        cmake \
        g++ \
        libboost-all-dev \
        libeigen3-dev \
        libgsl-dev \
        python3 \
        python3-dev \
        python3-pip \
        python3-venv \
        && \
    apt-get clean && \
    rm -rf /var/lib/apt/lists/*

# The model's CMakeLists.txt sets no build type; without Release it is compiled unoptimised,
# which is several times slower for the same output.
RUN git init -q "${UC_GRASSLAND_MODEL_DIR}" && \
    git -C "${UC_GRASSLAND_MODEL_DIR}" fetch -q --depth 1 "${UC_GRASSLAND_MODEL_REPO}" "${UC_GRASSLAND_MODEL_REF}" && \
    git -C "${UC_GRASSLAND_MODEL_DIR}" checkout -q FETCH_HEAD && \
    cmake -S "${UC_GRASSLAND_MODEL_DIR}" -B "${UC_GRASSLAND_MODEL_DIR}/build" -DCMAKE_BUILD_TYPE=Release && \
    cmake --build "${UC_GRASSLAND_MODEL_DIR}/build" --target GRASSMIND3 --parallel "$(nproc)" && \
    rm -rf "${UC_GRASSLAND_MODEL_DIR}/.git"

# The eccodes Python package ships its own libeccodes (eccodeslib), which cfgrib uses,
# so no system eccodes build is needed.
RUN git clone --depth 1 --branch "${UC_GRASSLAND_REF}" "${UC_GRASSLAND_REPO}" "${UC_GRASSLAND_DIR}" && \
    rm -rf "${UC_GRASSLAND_DIR}/.git" && \
    python3 -m venv "${UC_GRASSLAND_VENV}" && \
    "${UC_GRASSLAND_VENV}/bin/pip" install --no-cache-dir --upgrade pip setuptools wheel && \
    "${UC_GRASSLAND_VENV}/bin/pip" install --no-cache-dir cfgrib eccodes "${UC_GRASSLAND_DIR}" && \
    "${UC_GRASSLAND_VENV}/bin/pip" install --no-cache-dir --no-deps --force-reinstall \
        "copernicus @ git+${UC_COPERNICUS_REPO}@${UC_COPERNICUS_REF}"

# Build stage for the Disease Outbreaks model: swifco-rs (UFZ), a Rust extension for Python.
# Rust stays here; the final image gets a virtualenv holding the compiled extension and OpenCV
# (for the run videos). The app's driver script is docker/disease_outbreaks/shiny.py.
# The extension (PyO3 / rust-numpy 0.17) predates NumPy 2, so the virtualenv layers on
# Ubuntu's python3-gdal, python3-shapely and python3-yaml, which bring NumPy 1.26.
FROM ${BASE_IMAGE} AS disease-build

ARG SWIFCO_REPO=https://git.ufz.de/ecoepi/swifco-rs.git
ARG SWIFCO_REF=85d0089160840cf0d5dabd4379e13655d43bbd63
ARG RUST_VERSION=1.85.0
ARG RUSTUP_SHA256=6aeece6993e902708983b209d04c0d1dbb14ebb405ddb87def578d41f920f56d

ENV RUSTUP_HOME=/usr/local/rustup
ENV CARGO_HOME=/usr/local/cargo
ENV PATH=/usr/local/cargo/bin:${PATH}

RUN apt-get update -qy && \
    apt-get install -qy \
        build-essential \
        python3 \
        python3-dev \
        python3-gdal \
        python3-pip \
        python3-shapely \
        python3-venv \
        python3-yaml \
        && \
    apt-get clean && \
    rm -rf /var/lib/apt/lists/*

RUN curl -fsSLo /tmp/rustup-init \
        https://static.rust-lang.org/rustup/archive/1.27.1/x86_64-unknown-linux-gnu/rustup-init && \
    echo "${RUSTUP_SHA256} /tmp/rustup-init" | sha256sum -c - && \
    chmod +x /tmp/rustup-init && \
    /tmp/rustup-init -y --no-modify-path --profile minimal --default-toolchain "${RUST_VERSION}" && \
    rm /tmp/rustup-init

RUN git clone "${SWIFCO_REPO}" /opt/swifco-rs && \
    git -C /opt/swifco-rs checkout "${SWIFCO_REF}"

RUN python3 -m venv --system-site-packages /opt/swifco-venv && \
    /opt/swifco-venv/bin/pip wheel --no-cache-dir --no-deps -w /tmp/wheels /opt/swifco-rs && \
    echo "numpy<2" > /tmp/constraints.txt && \
    /opt/swifco-venv/bin/pip install --no-cache-dir -c /tmp/constraints.txt \
        /tmp/wheels/swifco_rs-*.whl \
        opencv-python-headless==4.10.0.84 && \
    /opt/swifco-venv/bin/pip uninstall -qy pip && \
    rm -rf /tmp/wheels /tmp/constraints.txt

FROM ${BASE_IMAGE}

ENV UC_GRASSLAND_DIR=/opt/uc-grassland
ENV UC_GRASSLAND_MODEL_DIR=/opt/uc-grassland-model
ENV UC_GRASSLAND_VENV=/opt/uc-grassland-venv
ENV PATH=${UC_GRASSLAND_VENV}/bin:${UC_GRASSLAND_MODEL_DIR}/build:${PATH}

# The virtualenvs link to the system interpreter, so the runtime needs python3 itself.
# The disease model's virtualenv also uses Ubuntu's GDAL, Shapely, YAML and NumPy packages.
RUN apt-get update -qy && \
    apt-get install -qy \
        python3 \
        python3-gdal \
        python3-shapely \
        python3-yaml \
        && \
    apt-get clean && \
    rm -rf /var/lib/apt/lists/*

COPY --from=grassland-build /opt/uc-grassland-model /opt/uc-grassland-model
COPY --from=grassland-build /opt/uc-grassland /opt/uc-grassland
COPY --from=grassland-build /opt/uc-grassland-venv /opt/uc-grassland-venv
COPY --from=disease-build /opt/swifco-venv /opt/swifco-venv
COPY --from=disease-build /opt/swifco-rs/LICENSE.md /opt/swifco-rs/LICENSE.md
RUN ln -sf "${UC_GRASSLAND_MODEL_DIR}/build/GRASSMIND3" /usr/local/bin/GRASSMIND3 && \
    ln -sfn "${UC_GRASSLAND_MODEL_DIR}" /uc-grassland-model && \
    ln -sfn "${UC_GRASSLAND_DIR}" /uc-grassland

COPY docker/grassland/run_pipeline_uc_grassland_local.sh /usr/local/bin/run_pipeline_uc_grassland_local.sh
RUN chmod +x /usr/local/bin/run_pipeline_uc_grassland_local.sh

# Copy application code to the filesystem root, so the project's app/ folder is /app.
# This layout and the bash entrypoint below match every image released up to v2026.04.28,
# which deployments (LifeWatch ShinyProxy) were set up against. Change them only together
# with every deployment's command, paths and mounts.
WORKDIR /
COPY . .
RUN mkdir -p /app/data/shared

EXPOSE 7860

ENTRYPOINT ["/bin/bash"]

CMD ["R", "--quiet", "-e", "shiny::runApp(host='0.0.0.0', port=7860)"]
