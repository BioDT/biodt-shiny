FROM ghcr.io/biodt/shiny-base:latest

ARG UC_GRASSLAND_REPO=https://github.com/BioDT/uc-grassland.git
ARG UC_GRASSLAND_REF=main
ARG UC_GRASSLAND_MODEL_REPO=https://github.com/BioDT/uc-grassland-model.git
ARG UC_GRASSLAND_MODEL_REF=unix
# copernicus weather package with the fast ERA5-Land time-series source
# (BioDT/general-copernicus-weather-data#5); switch to "main" once that PR is merged.
ARG UC_COPERNICUS_REPO=https://github.com/BioDT/general-copernicus-weather-data.git
ARG UC_COPERNICUS_REF=era5-land-timeseries

ENV UC_GRASSLAND_DIR=/opt/uc-grassland
ENV UC_GRASSLAND_MODEL_DIR=/opt/uc-grassland-model
ENV UC_GRASSLAND_VENV=/opt/uc-grassland-venv
ENV LD_LIBRARY_PATH=/usr/local/lib:${LD_LIBRARY_PATH}
ENV PATH=${UC_GRASSLAND_VENV}/bin:${UC_GRASSLAND_MODEL_DIR}/build:${PATH}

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
        wget \
        && \
    apt-get clean && \
    rm -rf /var/lib/apt/lists/*

RUN cd /tmp && \
    wget https://confluence.ecmwf.int/download/attachments/45757960/eccodes-2.39.0-Source.tar.gz && \
    tar -xzf eccodes-2.39.0-Source.tar.gz && \
    cmake -S eccodes-2.39.0-Source -B eccodes-build -DCMAKE_INSTALL_PREFIX=/usr/local && \
    cmake --build eccodes-build --parallel "$(nproc)" && \
    cmake --install eccodes-build && \
    ldconfig && \
    rm -rf /tmp/eccodes-*

RUN git clone --depth 1 --branch "${UC_GRASSLAND_MODEL_REF}" "${UC_GRASSLAND_MODEL_REPO}" "${UC_GRASSLAND_MODEL_DIR}" && \
    cmake -S "${UC_GRASSLAND_MODEL_DIR}" -B "${UC_GRASSLAND_MODEL_DIR}/build" && \
    cmake --build "${UC_GRASSLAND_MODEL_DIR}/build" --target GRASSMIND3 --parallel "$(nproc)" && \
    ln -sf "${UC_GRASSLAND_MODEL_DIR}/build/GRASSMIND3" /usr/local/bin/GRASSMIND3 && \
    ln -sfn "${UC_GRASSLAND_MODEL_DIR}" /uc-grassland-model

RUN git clone --depth 1 --branch "${UC_GRASSLAND_REF}" "${UC_GRASSLAND_REPO}" "${UC_GRASSLAND_DIR}" && \
    python3 -m venv "${UC_GRASSLAND_VENV}" && \
    "${UC_GRASSLAND_VENV}/bin/pip" install --upgrade pip setuptools wheel && \
    "${UC_GRASSLAND_VENV}/bin/pip" install cfgrib eccodes "${UC_GRASSLAND_DIR}" && \
    "${UC_GRASSLAND_VENV}/bin/pip" install --no-deps --force-reinstall \
        "copernicus @ git+${UC_COPERNICUS_REPO}@${UC_COPERNICUS_REF}" && \
    ln -sfn "${UC_GRASSLAND_DIR}" /uc-grassland

COPY docker/grassland/run_pipeline_uc_grassland_local.sh /usr/local/bin/run_pipeline_uc_grassland_local.sh
RUN chmod +x /usr/local/bin/run_pipeline_uc_grassland_local.sh

# Copy application code
WORKDIR /app
COPY . .
RUN mkdir -p /app/data/shared

EXPOSE 7860

# Override the entrypoint of the base image
ENTRYPOINT []

CMD ["R", "--quiet", "-e", "shiny::runApp(host='0.0.0.0', port=7860)"]
