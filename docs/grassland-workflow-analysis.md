# Grassland workflow and Kubernetes data preparation

Evaluated locally on 21 October 2026 using Docker on this Mac and the deployment image's installed R, Python, and C++ code. No deployment-system access or Kubernetes-cluster test was used or required.

Updated on 6 November 2026: prepared inputs belong in the `grassland` folder of the LifeWatch S3 storage, exposed to the application through the persistent read-only filesystem root configured as `data_path`. They are not bundled into the Docker image. Native execution now looks up complete, matching prepared inputs there before attempting live acquisition.

The production lookup was verified locally against real prepared inputs in the LifeWatch folder layout, using a read-only root filesystem, read-only inputs, disabled networking, and separate writable scratch. All eleven runs and output validation completed in **100.47 seconds**; see [the prepared-storage test result](grassland-workflow-audit/lifewatch-prepared-summary.json). Updated R modules were mounted into the existing local runtime image for this test; no deployment or S3 publication was performed.

The largest speed improvement is to publish small, prepared inputs for selected locations on the read-only mount. Whole national rasters are unnecessary for this use case. The real Halle input bundle for 2024-2025 is **58,978 bytes**. Replaying the application backend with that bundle completed all eleven model replicates and output collection in **98.77 seconds**. Fresh acquisition still reaches a long-running CDS request; it is not an end-to-end pass for arbitrary locations.

## Test results

| Check | Result | Interpretation |
| --- | --- | --- |
| Saved full Halle run from 14 October | Input preparation and eleven simulations completed; outputs collected | The earlier run eventually finished after the interactive investigation ended. |
| Fresh replay on 21 October | 98.77 seconds; eleven newly generated PFT output files | Real prepared inputs were read through a read-only Docker mount. Only acquisition was replaced by copying those inputs into scratch space. |
| Strict local read-only replay | 96.46 seconds; eleven files pass validation and match the first replay byte for byte | Docker root filesystem and reference mount were read-only, networking was disabled, and only `/tmp` and the audit output/workspace mount were writable. |
| Output checks | All eleven files cover 2024-01-01 to 2025-12-31, with 2,193 rows each; finite percentages in 0-100 and daily totals of 0 or approximately 100 | File structure and basic numerical checks pass. This is not ecological validation. |
| App output readers | 2,193 plant rows, five weather series, eight management events, twenty soil layers | The R code used to populate the application can read the fresh outputs. Configuration metadata has a separate defect described below. |
| Fresh acquisition on 21 October | Land-cover preparation completed; the first missing weather period was accepted by CDS; the controlled check stopped after 90.57 seconds | No new complete cold-download success is claimed. The timeout is an audit limit, not an application limit. |
| Existing R unit tests | 19 assertions passed | Orchestration and progress tests remain green. |

Replay timing is measured in an amd64 Linux image emulated on this ARM Mac, not on Kubernetes hardware. See [replay summary](grassland-workflow-audit/replay-summary.json), [read-only replay summary](grassland-workflow-audit/readonly-replay-summary.json), [stage timings](grassland-workflow-audit/replay-stage-timings.tsv), [live summary](grassland-workflow-audit/live-summary.json), and [input sizes and hashes](grassland-workflow-audit/input-inventory.json).

The earlier full run spent **4,876.23 seconds (81.27 minutes)** preparing inputs. Five CDS accepted-to-successful intervals totalled **4,453.34 seconds (74.22 minutes)**, approximately 91% of input preparation. Individual waits ranged from 6.35 to 24.56 minutes. These are queue and server-processing delays, not transfer time proportional to file size. GRASSMIND subsequently reported about 8-9 seconds per replicate. The measured replay spends 95.44 seconds in the eleven-replicate stage and less than two seconds in the other native stages combined; worker startup and polling account for the remaining elapsed time.

## Pipeline from the code

```mermaid
flowchart TD
  A[Shiny coordinates or DEIMS selection and year range] --> B[Background R worker]
  B --> C[Copy model template into writable workspace]
  C --> D[Python input preparation]
  D --> E[Historical land-cover checks]
  E --> F[ERA5-Land weather acquisition and daily conversion]
  F --> G[SoilGrids and HiHydroSoil point extraction]
  G --> H[Management observations or assumed schedules]
  H --> I[Stage inputs and write model configuration]
  I --> J[Eleven sequential GRASSMIND runs with seeds 0 to 10]
  J --> K[Collect files and load R chart and table data]
  L[Read-only LifeWatch grassland inputs via data_path] -. matching prepared inputs .-> I
```

The R entry point is [grassland_dynamics_location.R](../app/view/grassland/grassland_dynamics/grassland_dynamics_location.R). It calls [pipeline_job.R](../app/logic/grassland/pipeline_job.R), which starts a separate R process. [native_pipeline.R](../app/logic/grassland/native_pipeline.R) executes eight separate shell steps, including Python preparation, configuration, eleven replicates, and output collection. Progress is read from the run log.

On a prepared-input miss, the Python preparation sequence is serial. It checks all configured historical land-cover maps, then prepares weather, soil, and management. On a complete prepared-input hit, the R orchestrator validates and copies the required input files to its writable workspace and bypasses Python acquisition entirely.

## Data dependencies and precomputation

| Data | Depends on location | Depends on requested years | What to publish for selected locations |
| --- | --- | --- | --- |
| Coordinates, country, elevation, DEIMS identity | Yes; distinguish site centroid from the actual plot | Usually no | A small location record with coordinate provenance, elevation, country, and stable identifier. |
| Land-cover checks | Yes, and on the selected map releases | No in the current workflow: it always checks fixed historical maps | The point classification result table with map year, source, and query provenance. The model does not consume the original raster after preparation. |
| Soil composition and hydraulic properties | Yes; SoilGrids and six HiHydroSoil depth layers are queried | No simulation-year dependency; the output is labelled 2020 | The prepared soil file and query protocol. It contains composition and twenty model depth layers. Refresh when the source or conversion changes. |
| Daily weather | Yes, including interpolation, time zone, and calculation methods | Yes | Daily values by location and complete calendar year, with coverage and conversion versions. Assemble only the requested dates into the model's expected file. |
| Management | Yes; sources include country maps, elevation rules, and certain site observations | Yes, including the range used for gap-filling | Source-year event counts/dates and applicability flags, then a small per-request conversion; alternatively exact-range prepared files under an explicit fixed management policy. |
| Plant traits and model defaults | Generic in this workflow | Start dates and seeds are set per run | Versioned templates in the image. These require no data download. |
| Simulation outputs | Yes | Yes; also depend on traits, management, model version, and seed | Compute per request. Final-result caching is a separate option for completely identical runs. |

### Weather acquisition

The installed Copernicus code requests hourly precipitation, 2 m temperature, and downward solar radiation. It uses a 0.1 degree grid area, interpolates to the location, handles local time, and converts to daily precipitation, temperature, daylight temperature, photosynthetically active radiation, day length, and potential evapotranspiration.

The request periods are four-month blocks, plus December before the selected first year and January after the last year. Therefore a range of N complete years needs **3N + 2 request periods**. For 2024-2025, this is eight periods, spanning December 2023 through January 2026. These extra months support temporal conversion; do not remove them from raw-data acquisition simply to make downloads shorter.

For each missing local GRIB file, the code tries the BioDT OPeNDAP mirror, then CDS. The mirror covered only three of eight periods in both the old log and the fresh test. CDS calls are serial. The optional FTP upload of newly acquired data was skipped because no FTP credentials were configured, so repeating the workflow does not automatically improve the shared mirror. A fixed modification-time cutoff, 2025-01-01, also affects raw-file reuse.

Prepared daily weather is the best small artifact to retain: it has already paid the queue, transfer, interpolation, and conversion cost. The measured file is 50,377 bytes for two years. Publish complete years so users can select supported subranges without new requests; preserve the original day values rather than recomputing derived variables under a different algorithm. Do not substitute one site's series for another site merely because they share a coarse grid cell.

### Land cover and soil

The land-cover routine does not stop after finding one map that labels a point as grassland. For German locations it queries fourteen map entries, including five HDA grassland years, five Schwieder years, and the 2017 Lange applicability map. The 2018 Lange entry is disabled in this routine because both years use the same underlying ATKIS grassland mask. The existing helper supports both files, but a selected-site catalog needs neither whole raster.

HDA mirror misses can require a live WEkEO request. Missing HDA credentials caused the previous retries and subsequent uninitialized `file_count` exception; changing to a DEIMS location does not remove this dependency. The deployed code retries six times with waits of 8, 16, 32, 64, and 128 seconds before the secondary exception obscures the cause.

Soil preparation performs an ISRIC composition query and extracts six depths of each configured HiHydroSoil hydraulic property using remote raster reads. It then maps the data to twenty 10 cm model layers. The final soil and provenance files for Halle occupy only 3,621 bytes. Neither the remote rasters nor repeated queries are needed for another run at that exact prepared location with the same source and conversion versions.

### Management needs a declared policy

The installed code's HDA and Schwieder data availability ends in 2021; Lange maps cover 2017 and 2018. The 2024-2025 example therefore does not use observed management for those years. It generates assumed mowing and fertilisation events, including a default of two mowing events per year. The generated file labels these events as assumed.

Default `fill_mode="mean"` uses available observations within the requested year range. Preparing a long range and then slicing management can change the result compared with preparing the selected short range. Store the small source-year observations and run the fill/conversion for each request, or explicitly define a catalog management policy and preserve its identity in the cache key and UI. Do not describe inferred schedules as measurements.

## Sizes and read-only catalog design

The real prepared Halle folder contains:

| Component | Bytes |
| --- | ---: |
| Land-cover result table | 2,515 |
| Soil plus provenance | 3,621 |
| Three management variants | 2,465 |
| Two years of daily weather | 50,377 |
| Total | **58,978** |

These are file-content bytes, not filesystem allocation. A rough extrapolation for similarly shaped data is about 30 MB for 100 selected locations over ten years, including small metadata and management records. This is a planning estimate, not a measured catalog. Provenance manifests and more complex management observations add to it.

The existing LifeWatch layout is retained: `<data_path>/grassland/scenarios/lat<latitude>_lon<longitude>/` contains `landCover/`, `soil/`, `weather/`, and `management/`. A preparation process outside the web request publishes data to LifeWatch S3 beforehand. Runtime pods only read the mounted files. A future version manifest should record coordinates, supported years, releases, units, conversion revisions, management policy, hashes, attribution, and acquisition time.

Direct access to the deployment system is not required to prepare or test these files. They can be prepared locally or in CI and uploaded through the LifeWatch S3 connection by the data publication process. The application does not upload, modify, or create files on that storage. `data_path` is the mounted filesystem root containing `grassland`, not an `s3://` URI. Changing prepared data does not require rebuilding the Docker image.

At runtime, the initial lookup requires weather and `GER_Schwieder` management filenames for the exact requested range, plus the location's 2020 soil file. It validates daily weather coverage, required columns, soil composition and layers, and management dates. A malformed matching bundle fails clearly; a missing or incomplete bundle uses the existing live preparation path. It does not silently use a nearby site or slice management from another range, because the gap-filling semantics can differ. Other management-source selection and yearly weather assembly remain future work.

For example, with `DATA_PATH=/lifewatch`, prepare these files under the S3-backed mount:

```text
/lifewatch/grassland/scenarios/lat51.391900_lon11.878700/
  weather/lat51.391900_lon11.878700__2024-01-01_2025-12-31__weather.txt
  soil/lat51.391900_lon11.878700__2020__soil.txt
  management/lat51.391900_lon11.878700__2024-01-01_2025-12-31__management__GER_Schwieder.txt
```

Matching query protocols, the land-cover result table, and weather attribution are copied alongside the selected model inputs when available. Only the selected period and management source are copied, rather than the entire reference directory.

## Kubernetes execution

Use two distinct storage roles:

- Mount the curated catalog and static application data read-only.
- Use writable per-pod scratch, for example an `emptyDir`, for session directories, model workspace, temporary downloads on misses, logs, and results. Point `BASE_PATH` to writable run storage, not into the read-only reference mount. An `emptyDir` is temporary and is removed with the pod, so result download or durable result storage needs a defined lifetime. See the [Kubernetes volume documentation](https://kubernetes.io/docs/concepts/storage/volumes/#emptydir).

A read-only mount does not prevent model execution. Local Compose mounts `/app/data` read-only, with `DATA_PATH=/app/data`, and stores new runs under the separate writable `BASE_PATH=/app/work/shared`. The direct-R default likewise separates `shared/` from `app/data/`. The raster fallback cache uses writable run storage, not `data_path`. Some upstream raster helpers try to update raster nodata metadata, another reason to consume prepared point data instead of reference rasters.

Grassland runs the native backend under every configuration, including `R_CONFIG_ACTIVE=k8s`: it executes in the Shiny pod, and the config `executor` setting no longer applies to it (it still selects how Honeybee and Disease Outbreaks start their models). The former separate Job with `ghcr.io/biodt/uc-grassland:latest` has been removed. Size the Shiny pod for a run: the Job requested 1 CPU and 2 GiB, limited to 2 CPU and 4 GiB; the model runs its replicates sequentially on one core. The pod also needs `DATA_PATH` with the prepared scenarios, a writable `BASE_PATH`, and `CDSAPI_URL`/`CDSAPI_KEY` for locations without prepared inputs.

Native execution already uses a background R worker. It keeps Shiny responsive, but results are still session-local; closing/reloading the tab or replacing the pod is not a durable job-resume mechanism.

The measured collected simulation output is about 101 MB. Most of it, 98.44 MB, is per-plant output; the eleven PFT files total 2.72 MB. If UI results are the primary requirement, evaluate making full per-plant retention optional. Preserve it when required for research. This primarily reduces storage and result-transfer cost, not the observed CDS wait.

## Correctness work before broader deployment

1. **Configuration metadata can refer to another run.** `read_project_config()` searches the global data directory, not the supplied `run_dir`. In the fresh replay it attached a 2018-2024 configuration to the 2024-2025 outputs. The model files themselves reference the correct 2024-2025 inputs. Resolve configuration from the selected run before relying on metadata or cache decisions.
2. **The model does not fail on every diagnostic.** There were 3,684 `Error (...)` lines in the replay, principally nitrogen/CN consistency messages. C++ `UTILS::handleError()` catches and prints its own exception, then continues. The replica script calls `os.system()` without checking its return value, and output collection masks some copy failures. Eleven valid output files prove execution and basic shape, not model scientific correctness or reliable error propagation.
3. **DEIMS identity is not forwarded to preparation.** R uses the ID for coordinate lookup and model metadata, but calls Python with a coordinate-only dictionary. Python's `coordinates['deims_id']` site-specific observation branches are consequently inactive. Propagate identity with explicit coordinates and verify the selected management source; changing an ID alone is not a tested speed optimization.
4. **Management configuration remains source-specific.** `modifyConfig.py` hardcodes a `GER_Schwieder` management file. Staging was normalized on 6 November so it no longer depends on pre-existing location directories, but other management sources still need explicit configuration support.
5. **Observed and assumed management must stay distinguishable.** The tested 2024-2025 result uses default schedules. A supported-site catalog needs an approved policy for years without measurements.

The prepared-input lookup preserves the current management-source and exact-period semantics. The remaining metadata, identity, and model-diagnostic findings have not been changed by that storage integration.

## Recommended order

1. Correct run-specific metadata, staging, DEIMS forwarding, and failure detection; validate one German and one non-German supported site.
2. Define a small approved site list, year coverage, and management policy; prepare the files offline and publish them under the LifeWatch S3 `grassland` folder.
3. Extend the initial exact-range lookup with manifest/hash/version validation and approved handling of subsets. Keep the separate writable workspace; avoid silently treating incomplete inputs as complete prepared data.
4. If arbitrary locations remain required, offer a distinct slow mode with validated credentials, bounded retries, continued progress, and a clear result lifetime. Consider an external prepared-data service or scheduled preparation instead of making interactive users wait on CDS.
5. Only then consider parallel model replicates. The current replica script rewrites one shared configuration and runner, so safe parallelism needs isolated replicate directories and resource bounds. It cannot solve the principal acquisition delay.

Another acquisition reduction is to select the required management source before fetching data. The current German path prepares three management variants even though `modifyConfig.py` selects only `GER_Schwieder`. Avoid fetching unused variants once the scientific source-selection policy is explicit. Do not replace the full historical land-cover comparison with a single check without likewise deciding which comparison results the application must retain.

## Reproduce the audit

The [integration driver](../tests/integration/grassland_workflow_audit.R) uses the same `start_pipeline_job()` and native orchestrator as the app. It is fixed to Halle, 2024-2025, for reproducibility; it is not a generic production API. `replay` replaces acquisition with a fixture copy; `prepared` tests the production lookup through `GRASSLAND_AUDIT_DATA_PATH`; `live` runs actual acquisition. All modes preserve a workspace and produce summaries; a timed-out live run exits nonzero. No browser click-through test is claimed for these backend checks.

From the repository root, with the existing prepared inputs and image available:

```bash
mkdir -p /tmp/grassland-audit-results
docker compose --env-file .Renviron run --rm --no-deps \
  -v "${PWD}:/audit/repo:ro" \
  -v /tmp/grassland-audit-results:/audit/results \
  -e GRASSLAND_AUDIT_MODE=replay \
  -e GRASSLAND_AUDIT_OUTPUT=/audit/results/replay \
  -e GRASSLAND_AUDIT_PREPARED_DIR=/audit/repo/app/data/shared/2026-10-14_10-29-29_tN1rmK09/grassland/2026-10-14_10-29-40/scenarios/lat51.391900_lon11.878700 \
  shiny R --vanilla --slave -f /audit/repo/tests/integration/grassland_workflow_audit.R
```

The output directory must not already exist. Use another output directory for another run. For live acquisition set `GRASSLAND_AUDIT_MODE=live`, omit the prepared-directory argument, and set `GRASSLAND_AUDIT_TIMEOUT_SECONDS` explicitly. Do not edit the mounted test script while it is executing. Local process termination does not cancel a job already submitted to CDS.

For the stricter local test, use the same driver with `docker run --platform linux/amd64 --read-only --network none --tmpfs /tmp:rw,exec,size=256m`, mount the prepared location folder read-only, and mount a fresh audit output directory writable. Set the same `GRASSLAND_AUDIT_MODE=replay`, `GRASSLAND_AUDIT_OUTPUT`, and `GRASSLAND_AUDIT_PREPARED_DIR` variables. This checks filesystem permissions and lack of network dependency locally; Kubernetes PVC permissions, scheduling, and service configuration still need deployment-team qualification.

Inspect bundle contents without changing them:

```bash
python3 tests/integration/grassland_input_inventory.py <prepared-location-folder>
```

## Model version

The findings above were measured with the model's `unix` branch (`ea57e5a`, October 2025). Since 25 December 2026 the app builds `main` pinned at `c99a085` (v0.2 plus later fixes); the pin is `UC_GRASSLAND_MODEL_REF` in the `Dockerfile`, `docker-compose.yml` and `.github/workflows/docker-build.yml`. Results differ from earlier runs because the model itself changed.

[`model_setup.R`](../app/logic/grassland/model_setup.R) holds what this version needs from the app. Check these points when moving the pin:

- Inputs live in `scenarios/<location>/{weather,soil,management}`, and the configuration holds bare file names.
- Soil files have a `LayerWidth[cm]` column. Prepared inputs and `ucgrassland` do not write it, so the pipeline adds the 10 cm the older model assumed.
- `pftOutputFile` is off in the model's template; the pipeline turns it on for the charts. Per-plant output stays off, which makes results much smaller.
- `stochasticSimulation` is off in the generic process setup; the pipeline turns it on, because the eleven replicates differ only by random seed and would otherwise be identical.
- The replica script still ignores failed runs, so the pipeline checks that all eleven PFT files reach the last simulated day.

## Source versions and references

Image: `biodt/shiny-app:local`, ID `sha256:04a4bdbeac9d9550c948de7d43c6ffb5910f8b8d9fde9cab304550cd663b1611`.

- [R orchestration](../app/logic/grassland/native_pipeline.R), [background worker](../app/logic/grassland/pipeline_job.R), [result loader](../app/logic/grassland/grassland_load_simulation_data.R), [metadata reader](../app/logic/grassland/grassland_soil_management_data_load.R), and [configuration](../config.yml).
- [uc-grassland preparation at ddff511](https://github.com/BioDT/uc-grassland/blob/ddff511ab179943e606d07f62f34040d2a0ed742/src/ucgrassland/prep_grassland_model_input_data.py), with `check_if_grassland.py`, `get_wekeo_data.py`, and `prep_management_data.py` in the same revision.
- [Copernicus request implementation at 21a2c3e](https://github.com/BioDT/general-copernicus-weather-data/blob/21a2c3e05237f4df0f4e5882d87ecc1453a936b5/src/copernicus/request_weather_data.py), plus `get_weather_data.py` and `convert_weather_data.py` in that revision.
- [Soil preparation at f46d3aa](https://github.com/BioDT/general-soilgrids-soil-data/blob/f46d3aa1599cdc199914e7178e132f249714578e/src/soilgrids/get_soil_data.py) and `download_soil_data.py` in the same revision.
- [Model replica script at ea57e5a](https://github.com/BioDT/uc-grassland-model/blob/ea57e5a01a3c0be7d413b27d1166de3a80010a1a/simulations/runReplicatedSimulations.py), plus `modifyConfig.py`, `src/module_plant/community.cpp`, and `src/utils/utils.cpp` in that revision.
- [ERA5-Land dataset and attribution](https://cds.climate.copernicus.eu/datasets/reanalysis-era5-land?tab=overview). Record the applicable data licences and attribution for each catalog source; a Python package licence does not license all its input datasets.
