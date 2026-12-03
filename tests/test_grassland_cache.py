import importlib.util
import os
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import numpy as np
import rasterio
from rasterio.transform import from_origin
import requests

spec = importlib.util.spec_from_file_location(
    "grassland_cache", Path(__file__).parents[1] / "docker/grassland/grassland_cache.py"
)
cache_module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(cache_module)


class CacheTests(unittest.TestCase):
    def test_cached_raster_avoids_download(self):
        with tempfile.TemporaryDirectory() as directory:
            target = Path(directory) / "GER_Lange_2017.tif"
            with rasterio.open(
                target, "w", driver="GTiff", width=1, height=1, count=1,
                dtype="uint8", crs="EPSG:4326", transform=from_origin(12, 52, 1, 1)
            ) as raster:
                raster.write(np.ones((1, 1, 1), dtype="uint8"))
            with patch.dict(os.environ, UC_GRASSLAND_CACHE_DIR=directory), \
                    patch.object(cache_module.requests, "get") as download, \
                    patch.object(cache_module.utils, "get_legend_from_file", return_value={1: "grassland"}):
                path, legend = cache_module.cached_lange_map("GER_Lange_2017")
                self.assertEqual(path, target)
                self.assertEqual(legend, {1: "grassland"})
                download.assert_not_called()

    def test_403_has_actionable_error(self):
        original = cache_module.maps.get_map_and_legend
        response = requests.Response()
        response.status_code = 403
        try:
            cache_module.install_cache()
            with tempfile.TemporaryDirectory() as directory, \
                    patch.dict(os.environ, UC_GRASSLAND_CACHE_DIR=directory), \
                    patch.object(cache_module.requests, "get", side_effect=requests.HTTPError(response=response)):
                with self.assertRaisesRegex(RuntimeError, "HTTP 403.*does not use CDS/HDA.*official Mendeley storage"):
                    cache_module.maps.get_map_and_legend("GER_Lange_2017")
                self.assertEqual(list(Path(directory).iterdir()), [])
        finally:
            cache_module.maps.get_map_and_legend = original


if __name__ == "__main__":
    unittest.main()
