#!/usr/bin/env bash

set -euo pipefail

require_env() {
  local name="$1"
  if [ -z "${!name:-}" ]; then
    echo "Error: required environment variable ${name} is not set" >&2
    exit 1
  fi
}

require_env LAT
require_env LON
require_env startYear
require_env endYear
require_env CDSAPI_KEY

DEIMS="${DEIMS:-}"
OUTPUT_DIR="${OUTPUT_DIR:-/output}"
UC_GRASSLAND_MODEL_TEMPLATE_DIR="${UC_GRASSLAND_MODEL_TEMPLATE_DIR:-${UC_GRASSLAND_MODEL_DIR:-/opt/uc-grassland-model}}"

LAT_FORMATTED=$(printf "%.6f" "$LAT")
LON_FORMATTED=$(printf "%.6f" "$LON")
WORK_ROOT=$(mktemp -d "${TMPDIR:-/tmp}/uc-grassland-run.XXXXXX")
MODEL_WORK_DIR="${WORK_ROOT}/uc-grassland-model"

cleanup() {
  if [ "${UC_GRASSLAND_KEEP_WORKDIR:-}" != "1" ]; then
    rm -rf "$WORK_ROOT"
  else
    echo "Keeping grassland work directory: ${WORK_ROOT}"
  fi
}
trap cleanup EXIT

echo "Running grassland pipeline with LAT=${LAT_FORMATTED}, LON=${LON_FORMATTED}, startYear=${startYear}, endYear=${endYear}, DEIMS=${DEIMS}"

mkdir -p "$OUTPUT_DIR"
cp -a "$UC_GRASSLAND_MODEL_TEMPLATE_DIR" "$MODEL_WORK_DIR"

cd "${MODEL_WORK_DIR}/scenarios"
python <<EOF
from ucgrassland import prep_grassland_model_input_data
prep_grassland_model_input_data([{'lat': ${LAT_FORMATTED}, 'lon': ${LON_FORMATTED}}], ${startYear}, ${endYear})
EOF

cd "$MODEL_WORK_DIR"
cp -r "scenarios/grasslandModelInputFiles/lat${LAT_FORMATTED}_lon${LON_FORMATTED}" "scenarios/lat${LAT_FORMATTED}_lon${LON_FORMATTED}"
rm -rf scenarios/grasslandModelInputFiles

cd simulations
mkdir -p "project_${LAT_FORMATTED}_${LON_FORMATTED}"
cp "project_template/latLAT_lonLON__startYear-01-01_endYear-12-31__configuration__generic_v1.txt" "project_${LAT_FORMATTED}_${LON_FORMATTED}/"
cp "project_template/latLAT_lonLON__startYear-01-01_endYear-12-31__outputWritingDates.txt" "project_${LAT_FORMATTED}_${LON_FORMATTED}/"
cp "project_template/runSimulation.cmd" "project_${LAT_FORMATTED}_${LON_FORMATTED}/" 2>/dev/null || true

cd "project_${LAT_FORMATTED}_${LON_FORMATTED}"
config_dir="$(pwd)"

mv "${config_dir}/latLAT_lonLON__startYear-01-01_endYear-12-31__configuration__generic_v1.txt" \
  "${config_dir}/lat${LAT_FORMATTED}_lon${LON_FORMATTED}__${startYear}-01-01_${endYear}-12-31__configuration__generic_v1.txt"

mv "${config_dir}/latLAT_lonLON__startYear-01-01_endYear-12-31__outputWritingDates.txt" \
  "${config_dir}/lat${LAT_FORMATTED}_lon${LON_FORMATTED}__${startYear}-01-01_${endYear}-12-31__outputWritingDates.txt"

python ../modifyConfig.py "$LAT_FORMATTED" "$LON_FORMATTED" "$startYear" "$endYear" "$DEIMS"

cat > runSimulation.sh <<EOF
#!/usr/bin/env bash
../../build/GRASSMIND3 "\${PWD}/lat${LAT_FORMATTED}_lon${LON_FORMATTED}__${startYear}-01-01_${endYear}-12-31__configuration__generic_v1.txt" "\${PWD}/stout.txt" "\${PWD}/sterr.txt"
EOF
chmod +x runSimulation.sh

python ../runReplicatedSimulations.py "$LAT_FORMATTED" "$LON_FORMATTED" "$startYear" "$endYear"

echo "Simulation completed successfully."

mkdir -p "${OUTPUT_DIR}/simulations/project_lat${LAT_FORMATTED}_lon${LON_FORMATTED}"
cp -r ./* "${OUTPUT_DIR}/simulations/project_lat${LAT_FORMATTED}_lon${LON_FORMATTED}/" 2>/dev/null || true

mkdir -p "${OUTPUT_DIR}/scenarios"
cp -r "${MODEL_WORK_DIR}/scenarios/lat${LAT_FORMATTED}_lon${LON_FORMATTED}/"* "${OUTPUT_DIR}/scenarios/"

mkdir -p "${OUTPUT_DIR}/parameters"
cp -r "${MODEL_WORK_DIR}/parameters/"* "${OUTPUT_DIR}/parameters/" 2>/dev/null || true

echo "Results saved to ${OUTPUT_DIR}/"
