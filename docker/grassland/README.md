The native pipeline caches the original Mendeley Lange land-cover rasters in
`UC_GRASSLAND_CACHE_DIR`. Compose keeps this writable fallback cache under
`shared/grassland-cache`, separate from the read-only `data_path` mount.

Prepared model inputs are read first from the LifeWatch S3 mount at
`<data_path>/grassland/scenarios/lat<latitude>_lon<longitude>/`. A complete,
validated match bypasses acquisition and therefore needs no raster cache.
These prepared inputs are maintained outside the Docker image. See
[the workflow analysis](../../docs/grassland-workflow-analysis.md#sizes-and-read-only-catalog-design).
Downloads are validated with rasterio and installed atomically; existing files
are reused without contacting Mendeley.

Downloads now use the official unsigned S3 storage targets returned by
Mendeley's download redirects, avoiding the website's browser challenge.
No manual downloads are required. The original download links are:

- `shared/grassland-cache/GER_Lange_2017.tif`: https://data.mendeley.com/public-files/datasets/m9rrv26dvf/files/98d7c7ab-0a8f-4c2f-a78f-6c1739ee9354/file_downloaded
- `shared/grassland-cache/GER_Lange_2018.tif`: https://data.mendeley.com/public-files/datasets/m9rrv26dvf/files/d871429a-b2a6-4592-b3e5-4650462a9ac3/file_downloaded

Both years may be required regardless of the simulation year range, because
the upstream package checks historical land-cover classifications.

For Kubernetes, mount a writable persistent volume and set
`UC_GRASSLAND_CACHE_DIR` to its cache directory. Populate it with the same files.
Do not substitute other years or classifications under these filenames.

Dataset: Land-use intensity quantification and management classifications in
grasslands of Germany 2017/2018, version 1.
Authors: Maximilian Lange, Hannes Feilhauer, Ingolf Kuhn, Daniel Doktor (2022).
DOI: https://doi.org/10.17632/m9rrv26dvf.1
License: CC BY 4.0, https://creativecommons.org/licenses/by/4.0/
License declaration: https://data.mendeley.com/datasets/m9rrv26dvf/1
The dataset credits the underlying grassland selection to GeoBasis-DE / BKG 2015.

The original files are `S2_Germany_2017_AOA_mowing.tif` and
`S2_Germany_2018_AOA_mowing.tif`: historical area-of-applicability rasters used
by the upstream grassland check. Cache sidecars preserve attribution, license,
original filename, and source URL. Downloads are checked for expected byte
size and readable raster metadata before caching (approximately 241 MB total).
