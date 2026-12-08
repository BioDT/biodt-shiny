import importlib.util
import os
from pathlib import Path
import unittest
from unittest.mock import MagicMock, patch

spec = importlib.util.spec_from_file_location(
    "grassland_weather", Path(__file__).parents[1] / "docker/grassland/grassland_weather.py"
)
weather_module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(weather_module)


class WeatherSourceTests(unittest.TestCase):
    def setUp(self):
        self.original = weather_module.prep_weather_data.get_weather_data
        self.upstream = MagicMock(return_value=None)
        weather_module.prep_weather_data.get_weather_data = self.upstream

    def tearDown(self):
        weather_module.prep_weather_data.get_weather_data = self.original

    def install(self, source=None):
        environment = {} if source is None else {"UC_GRASSLAND_WEATHER_SOURCE": source}
        with patch.dict(os.environ, environment, clear=False):
            if source is None:
                os.environ.pop("UC_GRASSLAND_WEATHER_SOURCE", None)
            return weather_module.install_weather_source()

    def test_timeseries_is_the_default(self):
        self.assertEqual(self.install(), "timeseries")
        weather_module.prep_weather_data.get_weather_data([2024], [{"lat": 51.0, "lon": 12.0}], target_folder="w")
        self.upstream.assert_called_once_with(
            [2024], [{"lat": 51.0, "lon": 12.0}], data_format="timeseries", target_folder="w"
        )

    def test_failure_falls_back_to_gridded_requests(self):
        self.upstream.side_effect = [RuntimeError("licence not accepted"), None]
        self.install("timeseries")
        with self.assertLogs(weather_module.logger, level="WARNING") as logs:
            weather_module.prep_weather_data.get_weather_data([2024], [{"lat": 51.0, "lon": 12.0}], months=[1])
        self.assertEqual(self.upstream.call_count, 2)
        self.assertEqual(self.upstream.call_args_list[1].kwargs, {"months": [1]})
        self.assertIn("licence not accepted", "\n".join(logs.output))

    def test_grib_keeps_upstream_function(self):
        self.assertEqual(self.install("GRIB"), "grib")
        self.assertIs(weather_module.prep_weather_data.get_weather_data, self.upstream)

    def test_explicit_data_format_is_respected(self):
        self.install()
        weather_module.prep_weather_data.get_weather_data([2024], [], data_format="netcdf")
        self.upstream.assert_called_once_with([2024], [], data_format="netcdf")

    def test_invalid_source_is_rejected(self):
        with self.assertRaisesRegex(ValueError, "UC_GRASSLAND_WEATHER_SOURCE must be one of"):
            self.install("era5")

    def test_copernicus_without_timeseries_keeps_upstream_function(self):
        with patch.object(weather_module, "timeseries_supported", return_value=False):
            self.assertEqual(self.install(), "grib")
        self.assertIs(weather_module.prep_weather_data.get_weather_data, self.upstream)


if __name__ == "__main__":
    unittest.main()
