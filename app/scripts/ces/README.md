# CES data preparation

`prepare_sdm_summary.R` prepares the species distribution model (SDM) data for the CES tabs. Averaging hundreds of Scotland-wide rasters is too slow while a user waits, so it is done once.

Input, in the CES data folder (`<data_path>/ces`):

- `sdms/<species>/prediction_<speciesKey>_*.tif`, with the layers `constrained` and `suitable_unrecorded`. Only these rasters are used; the reports and RDS files can stay out of the deployment.
- `cairngorms_sp_list.csv`: names, groups and pictures of the species. Species missing here are not shown.

Output, in `<data_path>/ces/sdms_summary`:

- `hotspots.tif`: mean probability of occurrence for each species group.
- `species.csv`: the raster file and the mean probability over Scotland for each species.

Run it from the project root whenever the SDMs or the species list change, then publish `sdms_summary` together with `sdms`:

```bash
Rscript app/scripts/ces/prepare_sdm_summary.R app/data/ces 4
```

The second argument is the number of parallel processes; each needs about 1 GB of memory. The script also lists species folders without a raster. Without `sdms_summary` the species maps still work, but the biodiversity hotspots are not shown.
