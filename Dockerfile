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
ARG UC_GRASSLAND_MODEL_REF=unix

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

RUN git clone --depth 1 --branch "${UC_GRASSLAND_MODEL_REF}" "${UC_GRASSLAND_MODEL_REPO}" "${UC_GRASSLAND_MODEL_DIR}" && \
    cmake -S "${UC_GRASSLAND_MODEL_DIR}" -B "${UC_GRASSLAND_MODEL_DIR}/build" && \
    cmake --build "${UC_GRASSLAND_MODEL_DIR}/build" --target GRASSMIND3 --parallel "$(nproc)" && \
    rm -rf "${UC_GRASSLAND_MODEL_DIR}/.git"

# The eccodes Python package ships its own libeccodes (eccodeslib), which cfgrib uses,
# so no system eccodes build is needed.
RUN git clone --depth 1 --branch "${UC_GRASSLAND_REF}" "${UC_GRASSLAND_REPO}" "${UC_GRASSLAND_DIR}" && \
    rm -rf "${UC_GRASSLAND_DIR}/.git" && \
    python3 -m venv "${UC_GRASSLAND_VENV}" && \
    "${UC_GRASSLAND_VENV}/bin/pip" install --no-cache-dir --upgrade pip setuptools wheel && \
    "${UC_GRASSLAND_VENV}/bin/pip" install --no-cache-dir cfgrib eccodes "${UC_GRASSLAND_DIR}"

FROM ${BASE_IMAGE}

ENV UC_GRASSLAND_DIR=/opt/uc-grassland
ENV UC_GRASSLAND_MODEL_DIR=/opt/uc-grassland-model
ENV UC_GRASSLAND_VENV=/opt/uc-grassland-venv
ENV PATH=${UC_GRASSLAND_VENV}/bin:${UC_GRASSLAND_MODEL_DIR}/build:${PATH}

# The virtualenv links to the system interpreter, so the runtime needs python3 itself.
RUN apt-get update -qy && \
    apt-get install -qy python3 && \
    apt-get clean && \
    rm -rf /var/lib/apt/lists/*

COPY --from=grassland-build /opt/uc-grassland-model /opt/uc-grassland-model
COPY --from=grassland-build /opt/uc-grassland /opt/uc-grassland
COPY --from=grassland-build /opt/uc-grassland-venv /opt/uc-grassland-venv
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
