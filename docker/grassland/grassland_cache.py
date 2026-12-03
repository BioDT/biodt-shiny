"""Use persistent copies of public Lange rasters without changing classifications."""

import os
import json
from pathlib import Path
import tempfile

import rasterio
import requests

from ucgrassland import check_if_grassland as maps
from ucgrassland import utils
from ucgrassland.logger_config import logger

DATASET = "https://doi.org/10.17632/m9rrv26dvf.1"
ATTRIBUTION = "Lange, Maximilian; Feilhauer, Hannes; Kuhn, Ingolf; Doktor, Daniel (2022)"
# Official public storage targets resolved from the version-1 Mendeley redirects.
SOURCES = {
    2017: ("3c83645b-a64c-42c4-8309-4613a22a462b", 125542242),
    2018: ("94b8061b-872e-46cf-a5f2-86e02c25cc9a", 115263905),
}
STORAGE_ROOT = "https://prod-dcd-datasets-public-files-eu-west-1.s3.eu-west-1.amazonaws.com/"


def validate_raster(path):
    with rasterio.open(path) as raster:
        if raster.crs is None or raster.count < 1:
            raise ValueError(f"Invalid land-cover raster: {path}")


def cached_lange_map(map_key):
    year = int(map_key.rsplit("_", 1)[1])
    cache = Path(os.environ.get("UC_GRASSLAND_CACHE_DIR", "landCoverCache"))
    cache.mkdir(parents=True, exist_ok=True)
    target = cache / f"GER_Lange_{year}.tif"
    if not target.exists():
        object_id, expected_size = SOURCES[year]
        url = STORAGE_ROOT + object_id
        temporary = None
        try:
            logger.info("Caching public land-cover raster %s", map_key)
            with requests.get(url, stream=True, timeout=(15, 120)) as response:
                response.raise_for_status()
                with tempfile.NamedTemporaryFile(dir=cache, delete=False) as output:
                    temporary = Path(output.name)
                    for chunk in response.iter_content(1024 * 1024):
                        output.write(chunk)
            if temporary.stat().st_size != expected_size:
                raise ValueError(f"Incomplete land-cover download for {map_key}")
            validate_raster(temporary)
            temporary.replace(target)
            target.with_suffix(".json").write_text(json.dumps({
                "dataset": DATASET, "attribution": ATTRIBUTION,
                "license": "CC BY 4.0",
                "license_url": "https://creativecommons.org/licenses/by/4.0/",
                "source": url, "year": year, "bytes": expected_size,
                "original_filename": f"S2_Germany_{year}_AOA_mowing.tif",
            }, indent=2) + "\n")
        except (requests.RequestException, rasterio.errors.RasterioError, ValueError) as error:
            status = getattr(getattr(error, "response", None), "status_code", None)
            raise RuntimeError(
                f"Public Mendeley land-cover download failed for {map_key}"
                f" (HTTP {status})" if status else
                f"Public Mendeley land-cover download or raster validation failed for {map_key}"
            ) from error
        finally:
            if temporary is not None:
                temporary.unlink(missing_ok=True)
    validate_raster(target)
    logger.info("Using cached land-cover raster: %s", target)
    return target, utils.get_legend_from_file(maps.get_map_specs(map_key))


def install_cache():
    original = maps.get_map_and_legend

    def get_map_and_legend(map_key, *, cache=None):
        if map_key.startswith("GER_Lange_"):
            try:
                return cached_lange_map(map_key)
            except RuntimeError as error:
                raise RuntimeError(
                    f"{error}. This public download does not use CDS/HDA credentials. "
                    "The official Mendeley storage endpoint could not be downloaded "
                    "or validated. Please retry and check network access and cache permissions."
                ) from error
        return original(map_key, cache=cache)

    maps.get_map_and_legend = get_map_and_legend
