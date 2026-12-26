# CES data preparation

`prepare_sdm_summary.R` prepares the species distribution model (SDM) data for the CES tabs. Averaging hundreds of Scotland-wide rasters is too slow while a user waits, so it is done once.

Input, in the CES data folder (`<data_path>/ces`):

- `sdms/<species>/prediction_<speciesKey>_*.tif`, with the layers `constrained` and `suitable_unrecorded`. The app reads these rasters.
- `sdms/<species>/prediction_<speciesKey>_*.RDS` and `scotland_ODMAP_report.docx`: the accuracy of the model and the DOI of the species records are taken from these. The app does not read them, so they can stay out of the deployment.
- `cairngorms_sp_list.csv`: names, groups and pictures of the species. Species missing here are not shown.

Output, in `<data_path>/ces/sdms_summary`:

- `hotspots.tif`: mean probability of occurrence for each species group.
- `species.csv`: for each species the raster file, the mean probability over Scotland, the accuracy of the model (`auc`) and the DOI of its records (`gbif_doi`).

Run it from the project root whenever the SDMs or the species list change, then publish `sdms_summary` together with `sdms`:

```bash
Rscript app/scripts/ces/prepare_sdm_summary.R app/data/ces 4
```

The second argument is the number of parallel processes; each needs about 1 GB of memory. The script also lists species folders without a raster. Without `sdms_summary` the species maps still work, but the biodiversity hotspots are not shown.
