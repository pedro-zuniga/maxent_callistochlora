"""NDVI y SAVI (Sentinel-2 mediana) via Earth Engine, por baldosas."""
from __future__ import annotations

import sys
import time
import urllib.request
from pathlib import Path

import ee

PROJECT = "mapbiomas-chile"
LON_MIN, LON_MAX = -74.0, -68.5
LAT_MIN, LAT_MAX = -40.0, -29.0
FECHA_INI, FECHA_FIN = "2019-01-01", "2020-12-31"
SAVI_L = 0.5
SCALE_M = 1000
N_LON, N_LAT = 3, 4


def imagen_ndvi_savi() -> ee.Image:
    region = ee.Geometry.Rectangle([LON_MIN, LAT_MIN, LON_MAX, LAT_MAX])
    s2 = (
        ee.ImageCollection("COPERNICUS/S2_SR_HARMONIZED")
        .filterBounds(region)
        .filterDate(FECHA_INI, FECHA_FIN)
        .filter(ee.Filter.lt("CLOUDY_PIXEL_PERCENTAGE", 25))
        .median()
    )
    nir = s2.select("B8").multiply(0.0001)
    red = s2.select("B4").multiply(0.0001)
    ndvi = s2.normalizedDifference(["B8", "B4"]).rename("ndvi")
    savi = (
        nir.subtract(red)
        .multiply(1.0 + SAVI_L)
        .divide(nir.add(red).add(SAVI_L))
        .rename("savi")
    )
    return ndvi.addBands(savi).unmask(-9999)


def mallas() -> list[tuple[float, float, float, float]]:
    tiles = []
    dlon = (LON_MAX - LON_MIN) / N_LON
    dlat = (LAT_MAX - LAT_MIN) / N_LAT
    for i in range(N_LON):
        for j in range(N_LAT):
            xmin = LON_MIN + i * dlon
            xmax = LON_MIN + (i + 1) * dlon
            ymin = LAT_MIN + j * dlat
            ymax = LAT_MIN + (j + 1) * dlat
            tiles.append((xmin, ymin, xmax, ymax))
    return tiles


def descargar_tile(img: ee.Image, banda: str, bbox: tuple, dest: Path) -> None:
    xmin, ymin, xmax, ymax = bbox
    region = ee.Geometry.Rectangle([xmin, ymin, xmax, ymax])
    url = img.select(banda).clip(region).getDownloadURL(
        {
            "scale": SCALE_M,
            "crs": "EPSG:4326",
            "region": region,
            "format": "GEO_TIFF",
            "filePerBand": False,
        }
    )
    dest.parent.mkdir(parents=True, exist_ok=True)
    last_err = None
    for intento in range(4):
        try:
            urllib.request.urlretrieve(url, dest)
            if dest.stat().st_size > 1000:
                return
        except Exception as e:  # noqa: BLE001
            last_err = e
            time.sleep(3 * (intento + 1))
            url = img.select(banda).clip(region).getDownloadURL(
                {
                    "scale": SCALE_M,
                    "crs": "EPSG:4326",
                    "region": region,
                    "format": "GEO_TIFF",
                    "filePerBand": False,
                }
            )
    raise RuntimeError(f"No se pudo bajar {dest}: {last_err}")


def main() -> int:
    out_dir = Path(sys.argv[1]) if len(sys.argv) > 1 else Path("datos/_gee")
    print("GEE: Initialize project=", PROJECT, flush=True)
    ee.Initialize(project=PROJECT)
    img = imagen_ndvi_savi()
    tiles = mallas()
    for banda in ("ndvi", "savi"):
        for k, bbox in enumerate(tiles, start=1):
            dest = out_dir / f"{banda}_tile{k:02d}.tif"
            print(f"GEE: {banda} baldosa {k}/{len(tiles)} {bbox}", flush=True)
            descargar_tile(img, banda, bbox, dest)
            print(f"  listo {dest.stat().st_size / 1e6:.2f} MB", flush=True)
    print("GEE: baldosas listas", flush=True)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
