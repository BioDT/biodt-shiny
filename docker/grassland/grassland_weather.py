"""Request ERA5-Land weather through the fast time-series dataset.

The upstream weather preparation (ucgrassland -> copernicus.get_weather_data) queues gridded
ERA5-Land requests per four-month period, which can take over an hour for a new location.
copernicus supports data_format="timeseries" (BioDT/general-copernicus-weather-data#5): one
request per location for the whole period, interpolated from the same grid points with the same
method, usually within a minute.

install_weather_source() makes the grassland weather preparation use it, falls back to the
gridded requests if the time-series request fails, and leaves the upstream behaviour unchanged
when UC_GRASSLAND_WEATHER_SOURCE=grib or when the installed copernicus lacks the option.
"""

import os

from copernicus import request_weather_data
from ucgrassland import prep_weather_data
from ucgrassland.logger_config import logger

SOURCE_VARIABLE = "UC_GRASSLAND_WEATHER_SOURCE"
SOURCES = ("timeseries", "grib")


def weather_source():
    """Weather source selected by UC_GRASSLAND_WEATHER_SOURCE ('timeseries' by default, or 'grib')."""
    source = os.environ.get(SOURCE_VARIABLE, "").strip().lower() or "timeseries"
    if source not in SOURCES:
        raise ValueError(
            f"{SOURCE_VARIABLE} must be one of {', '.join(SOURCES)}, not '{source}'."
        )
    return source


def timeseries_supported():
    """Whether the installed copernicus package offers data_format='timeseries'."""
    return hasattr(request_weather_data, "download_timeseries_data")


def install_weather_source():
    """Route ucgrassland's weather requests to the selected source. Returns the source in use."""
    source = weather_source()
    if source == "grib":
        logger.info("Weather source: gridded ERA5-Land requests (%s=grib).", SOURCE_VARIABLE)
        return "grib"
    if not timeseries_supported():
        logger.warning(
            "Installed copernicus package has no ERA5-Land time-series support; "
            "using gridded requests."
        )
        return "grib"

    original = prep_weather_data.get_weather_data

    def get_weather_data(years, coordinates_list, **kwargs):
        if "data_format" in kwargs:
            return original(years, coordinates_list, **kwargs)
        try:
            return original(years, coordinates_list, data_format="timeseries", **kwargs)
        except Exception as error:  # noqa: BLE001 - any failure falls back to the upstream default
            logger.warning(
                "ERA5-Land time-series request failed (%s: %s); "
                "falling back to gridded ERA5-Land requests.",
                type(error).__name__,
                error,
            )
            return original(years, coordinates_list, **kwargs)

    prep_weather_data.get_weather_data = get_weather_data
    logger.info("Weather source: ERA5-Land time series (fallback: gridded requests).")
    return "timeseries"
