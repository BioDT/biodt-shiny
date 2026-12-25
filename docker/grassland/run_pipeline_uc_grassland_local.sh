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
LOCATION="lat${LAT_FORMATTED}_lon${LON_FORMATTED}"
# The model repository ships example scenarios for some sites; replace them.
rm -rf "scenarios/${LOCATION}"
mv "scenarios/grasslandModelInputFiles/${LOCATION}" "scenarios/${LOCATION}"
rm -rf scenarios/grasslandModelInputFiles

# Keep the steps below in line with app/logic/grassland/model_setup.R.
# The model reads each layer's width from the soil file; ucgrassland does not write it yet.
SOIL_FILE="scenarios/${LOCATION}/soil/${LOCATION}__2020__soil.txt"
awk -v width=10 'BEGIN { FS = OFS = "\t" }
  $1 == "Layer" { layers = 1; add = ($2 !~ /^LayerWidth/); if (add) $1 = $1 OFS "LayerWidth[cm]"; print; next }
  layers && add && NF > 1 { $1 = $1 OFS width }
  { print }
  END { exit !layers }' "$SOIL_FILE" > soil.tmp
mv soil.tmp "$SOIL_FILE"

# Set a key in a model settings file; fails if the file has no such key.
set_model_option() {
  awk -v key="$2" -v value="$3" '$1 == key { print key "\t" value; found = 1; next }
    { print }
    END { if (!found) { print "No " key " entry in " FILENAME > "/dev/stderr"; exit 1 } }' "$1" > option.tmp
  mv option.tmp "$1"
}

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
set_model_option "${LOCATION}__${startYear}-01-01_${endYear}-12-31__configuration__generic_v1.txt" pftOutputFile true
set_model_option "../../parameters/BioDT-generic/process_setup__generic_v1.txt" stochasticSimulation true

cat > runSimulation.sh <<EOF
#!/usr/bin/env bash
../../build/GRASSMIND3 "\${PWD}/lat${LAT_FORMATTED}_lon${LON_FORMATTED}__${startYear}-01-01_${endYear}-12-31__configuration__generic_v1.txt" "\${PWD}/stout.txt" "\${PWD}/sterr.txt"
EOF
chmod +x runSimulation.sh

python ../runReplicatedSimulations.py "$LAT_FORMATTED" "$LON_FORMATTED" "$startYear" "$endYear"

# The runner ignores the model's exit status, so check that every replicate finished.
complete=0
for f in output/*__outputPFT__*.txt; do
  if tail -n 1 "$f" 2>/dev/null | grep -q "^${endYear}-12-31"; then
    complete=$((complete + 1))
  fi
done
if [ "$complete" -ne 11 ]; then
  echo "Error: only ${complete} of 11 replicates completed" >&2
  exit 1
fi

echo "Simulation completed successfully."

mkdir -p "${OUTPUT_DIR}/simulations/project_lat${LAT_FORMATTED}_lon${LON_FORMATTED}"
cp -r ./* "${OUTPUT_DIR}/simulations/project_lat${LAT_FORMATTED}_lon${LON_FORMATTED}/" 2>/dev/null || true

mkdir -p "${OUTPUT_DIR}/scenarios"
cp -r "${MODEL_WORK_DIR}/scenarios/lat${LAT_FORMATTED}_lon${LON_FORMATTED}/"* "${OUTPUT_DIR}/scenarios/"

mkdir -p "${OUTPUT_DIR}/parameters"
cp -r "${MODEL_WORK_DIR}/parameters/"* "${OUTPUT_DIR}/parameters/" 2>/dev/null || true

echo "Results saved to ${OUTPUT_DIR}/"
