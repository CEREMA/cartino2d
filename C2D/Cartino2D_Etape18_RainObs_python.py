"""Lot 2 Etape 18 : preparation des donnees radar etendues et pluviometres (MF, EDF, Netatmo, StatIC)."""

import csv
from datetime import datetime, timedelta, timezone
import glob
import gzip
import hashlib
import json
import math
import os
import re
import shutil
import statistics
import time
import urllib.error
import urllib.parse
import urllib.request

import numpy as np
from PIL import Image
from pyproj import CRS as PyProjCRS, Transformer

try:
    import rasterio
except ImportError:
    rasterio = None

_RIO_PROJ_DIR = (
    os.path.join(os.path.dirname(rasterio.__file__), "proj_data")
    if rasterio is not None
    else ""
)
if rasterio is not None and os.path.isdir(_RIO_PROJ_DIR) and "postgis" in os.environ.get("PROJ_LIB", "").lower():
    os.environ["PROJ_LIB"] = _RIO_PROJ_DIR
    os.environ["PROJ_DATA"] = _RIO_PROJ_DIR

try:
    from zoneinfo import ZoneInfo
except ImportError:
    ZoneInfo = None

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
import sys

if SCRIPT_DIR not in sys.path:
    sys.path.insert(0, SCRIPT_DIR)

from Cartino2D_Etape17_Video_python import load_spatial_rain_txt, parse_datetime_value


RAIN_PALETTES = {
    "intensite_mmh": {
        "title": "Radar / Intensite (mm/h)",
        "unit": "mm/h",
        "bounds": [0.1, 0.5, 1.0, 2.0, 4.0, 7.0, 12.0, 20.0, 35.0, 60.0, 100.0, 150.0],
    },
    "cumul_5min": {
        "title": "Pluie 5-6 min (mm)",
        "unit": "mm",
        "bounds": [0.1, 0.2, 0.5, 1.0, 2.0, 4.0, 7.0, 12.0, 20.0, 35.0, 50.0, 80.0],
    },
    "cumul_1h": {
        "title": "Cumul 1 h (mm)",
        "unit": "mm",
        "bounds": [0.5, 1.0, 2.0, 5.0, 10.0, 15.0, 20.0, 30.0, 40.0, 50.0, 70.0, 100.0],
    },
}

# Palette discrete operationnelle Meteo-France / Infoclimat (+ extreme > dernier seuil)
RAIN_COLORS_HEX = [
    "#C6E2FF", "#7FBFFF", "#3385FF", "#66CC66", "#1A9850", "#99CC00",
    "#FFFF00", "#FFA500", "#FF4500", "#CC0000", "#990099", "#FF99FF",
]


def _hex_to_rgb(hex_str):
    h = hex_str.lstrip("#")
    return [int(h[0:2], 16), int(h[2:4], 16), int(h[4:6], 16)]


def _fmt_num(val):
    if abs(val - round(val)) < 1e-6:
        return str(int(round(val)))
    return f"{val:g}"


def build_rain_palette(mode="intensite_mmh"):
    """Construire la palette discrete (classe 0 transparente) pour radar et pluviometres."""
    spec = RAIN_PALETTES.get(mode, RAIN_PALETTES["intensite_mmh"])
    bounds = list(spec["bounds"])
    n_classes = len(bounds)
    colors = (RAIN_COLORS_HEX + [RAIN_COLORS_HEX[-1]] * n_classes)[:n_classes]

    rgba_list = [[0, 0, 0, 0]]
    legend = []
    for idx in range(n_classes):
        rgb = _hex_to_rgb(colors[idx])
        rgba_list.append([rgb[0], rgb[1], rgb[2], 255])
        if idx < n_classes - 1:
            lbl = f"{_fmt_num(bounds[idx])} - {_fmt_num(bounds[idx + 1])}"
        else:
            lbl = f"> {_fmt_num(bounds[idx])}"
        legend.append({"color": colors[idx], "label": lbl})

    return {
        "mode": mode if mode in RAIN_PALETTES else "intensite_mmh",
        "title": spec["title"],
        "unit": spec["unit"],
        "bounds": bounds,
        "colors": colors,
        "rgba_list": rgba_list,
        "legend": legend,
    }


def save_indexed_rain_png(grid, pal_info, out_path):
    """Quantifier une grille float vers PNG 8-bit indexe avec transparence sous le seuil."""
    bounds = np.asarray(pal_info["bounds"], dtype=np.float64)
    arr = np.asarray(grid, dtype=np.float64)
    cls_grid = np.zeros(arr.shape, dtype=np.uint8)
    valid = np.isfinite(arr) & (arr >= bounds[0])
    if np.any(valid):
        # Classe 1..N (0 reste transparent sous bounds[0])
        bins = np.searchsorted(bounds, arr[valid], side="right")
        cls_grid[valid] = np.clip(bins, 1, len(bounds)).astype(np.uint8)

    pil_pal = []
    for r, g, b, _a in pal_info["rgba_list"]:
        pil_pal.extend([int(r), int(g), int(b)])
    pil_pal.extend([0] * (768 - len(pil_pal)))

    os.makedirs(os.path.dirname(out_path), exist_ok=True)
    img = Image.fromarray(cls_grid, mode="P")
    img.putpalette(pil_pal)
    img.save(out_path, format="PNG", transparency=0, optimize=False, compress_level=3)


def _paris_offset_hours(dt_naive):
    """Calculer le decalage Europe/Paris (CET=+1, CEST=+2) sans dependance tzdata."""
    year = dt_naive.year
    # Dernier dimanche de mars a 01:00 UTC (02:00 locale)
    mar31 = datetime(year, 3, 31, 1, 0, 0)
    dst_start_utc = mar31 - timedelta(days=(mar31.weekday() + 1) % 7)
    # Dernier dimanche d'octobre a 01:00 UTC (03:00 locale CEST)
    oct31 = datetime(year, 10, 31, 1, 0, 0)
    dst_end_utc = oct31 - timedelta(days=(oct31.weekday() + 1) % 7)
    if (dst_start_utc + timedelta(hours=1)) <= dt_naive < (dst_end_utc + timedelta(hours=2)):
        return 2
    return 1


def _to_utc_epoch(dt_val, tz_name="UTC"):
    """Convertir un datetime naif/avec fuseau en secondes epoch UTC."""
    if dt_val is None:
        return None
    if dt_val.tzinfo is not None:
        return int(round(dt_val.astimezone(timezone.utc).timestamp()))

    tz_low = str(tz_name or "UTC").strip().lower()
    if tz_low in ("paris", "europe/paris", "cet", "cest", "local"):
        if ZoneInfo is not None:
            try:
                aware = dt_val.replace(tzinfo=ZoneInfo("Europe/Paris"))
                return int(round(aware.astimezone(timezone.utc).timestamp()))
            except Exception:
                pass
        off_h = _paris_offset_hours(dt_val)
        return int(round((dt_val - timedelta(hours=off_h)).replace(tzinfo=timezone.utc).timestamp()))
    return int(round(dt_val.replace(tzinfo=timezone.utc).timestamp()))


def _epoch_to_iso(t_utc_sec):
    return datetime.fromtimestamp(int(t_utc_sec), tz=timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def _parse_any_timestamp(val, tz_name="UTC"):
    """Parser horodatage Unix, ISO-8601, AAAAMMJJHHMN, ou date/heure usuelles -> epoch UTC."""
    if val is None:
        return None
    if isinstance(val, (int, float)) and not isinstance(val, bool):
        fval = float(val)
        if not math.isfinite(fval):
            return None
        # Heuristic : si >= 1e11, format AAAAMMJJHHMM (ex. 202610190115) ou ms Unix
        if 190001010000 <= fval <= 299912312359:
            s_val = str(int(round(fval)))
            return _parse_any_timestamp(s_val, tz_name=tz_name)
        if fval > 1e12:
            return int(round(fval / 1000.0))
        return int(round(fval))

    s = str(val).strip()
    if not s:
        return None
    if re.fullmatch(r"\d{12}", s):
        dt = datetime.strptime(s, "%Y%m%d%H%M")
        return _to_utc_epoch(dt, tz_name=tz_name)
    if re.fullmatch(r"\d{14}", s):
        dt = datetime.strptime(s, "%Y%m%d%H%M%S")
        return _to_utc_epoch(dt, tz_name=tz_name)
    if re.fullmatch(r"\d{10}(\.\d+)?", s):
        return int(round(float(s)))

    iso_s = s.replace("Z", "+00:00")
    try:
        dt = datetime.fromisoformat(iso_s)
        return _to_utc_epoch(dt, tz_name=tz_name)
    except Exception:
        pass

    dt = parse_datetime_value(s)
    return _to_utc_epoch(dt, tz_name=tz_name)


def _parse_filename_timestamp(filepath, tz_name="UTC"):
    """Extraire une date/heure d'un nom de fichier raster radar."""
    base = os.path.splitext(os.path.basename(filepath))[0]
    patterns = [
        (r"(\d{4})(\d{2})(\d{2})[_T-](\d{2})(\d{2})(\d{2})", True),
        (r"(\d{4})(\d{2})(\d{2})[_T-](\d{2})(\d{2})", False),
        (r"(\d{4})-(\d{2})-(\d{2})[_T](\d{2})[:-](\d{2})[:-](\d{2})", True),
        (r"(\d{4})-(\d{2})-(\d{2})[_T](\d{2})[:-](\d{2})", False),
        (r"(\d{4})(\d{2})(\d{2})(\d{2})(\d{2})(\d{2})", True),
        (r"(\d{4})(\d{2})(\d{2})(\d{2})(\d{2})", False),
    ]
    for pat, has_sec in patterns:
        m = re.search(pat, base)
        if m:
            nums = [int(g) for g in m.groups()]
            sec = nums[5] if has_sec else 0
            dt = datetime(nums[0], nums[1], nums[2], nums[3], nums[4], sec)
            return _to_utc_epoch(dt, tz_name=tz_name)
    return None


def _crs_to_pyproj(rcrs, fallback_epsg):
    if rcrs is None:
        return f"EPSG:{int(fallback_epsg)}"
    for attr in ("to_epsg", "to_wkt", "to_proj4", "to_string"):
        if hasattr(rcrs, attr):
            try:
                val = getattr(rcrs, attr)()
                if not val:
                    continue
                if attr == "to_epsg":
                    return f"EPSG:{int(val)}"
                return PyProjCRS.from_user_input(val)
            except Exception:
                continue
    try:
        return PyProjCRS.from_user_input(rcrs)
    except Exception:
        return f"EPSG:{int(fallback_epsg)}"


def _compute_extended_mercator_bounds(basin_bounds_crs, crs_epsg, buffer_km=50.0, clip_merc_bounds=None):
    """Calculer les bornes EPSG:3857 elargies de buffer_km autour du BV."""
    xmin, xmax, ymin, ymax = [float(v) for v in basin_bounds_crs]
    buf_m = max(0.0, float(buffer_km)) * 1000.0
    ext_xmin, ext_xmax = xmin - buf_m, xmax + buf_m
    ext_ymin, ext_ymax = ymin - buf_m, ymax + buf_m

    tr = Transformer.from_crs(f"EPSG:{int(crs_epsg)}", "EPSG:3857", always_xy=True)
    bx = np.linspace(ext_xmin, ext_xmax, 9)
    by = np.linspace(ext_ymin, ext_ymax, 9)
    edge_x = np.concatenate([bx, np.full(9, ext_xmax), bx[::-1], np.full(9, ext_xmin)])
    edge_y = np.concatenate([np.full(9, ext_ymin), by, np.full(9, ext_ymax), by[::-1]])
    mx, my = tr.transform(edge_x, edge_y)
    mx_min, mx_max = float(np.min(mx)), float(np.max(mx))
    my_min, my_max = float(np.min(my)), float(np.max(my))

    if clip_merc_bounds is not None:
        cxmin, cxmax, cymin, cymax = clip_merc_bounds
        if cxmax > mx_min and cxmin < mx_max and cymax > my_min and cymin < my_max:
            mx_min = max(mx_min, cxmin)
            mx_max = min(mx_max, cxmax)
            my_min = max(my_min, cymin)
            my_max = min(my_max, cymax)
    return mx_min, mx_max, my_min, my_max


def _mercator_grid_and_wgs84(mx_min, mx_max, my_min, my_max, dst_crs, max_dim=700):
    """Construire la grille EPSG:3857 cible (row 0 = Nord) + bornes WGS84 pour Leaflet."""
    tr_wgs = Transformer.from_crs("EPSG:3857", "EPSG:4326", always_xy=True)
    lons, lats = tr_wgs.transform([mx_min, mx_max], [my_min, my_max])
    bounds_wgs84 = [[float(lats[0]), float(lons[0])], [float(lats[1]), float(lons[1])]]

    dx = max(mx_max - mx_min, 1.0)
    dy = max(my_max - my_min, 1.0)
    if dx >= dy:
        nx = int(max_dim)
        ny = max(120, int(round(max_dim * dy / dx)))
    else:
        ny = int(max_dim)
        nx = max(120, int(round(max_dim * dx / dy)))

    mx_vec = np.linspace(mx_min, mx_max, nx)
    my_vec = np.linspace(my_max, my_min, ny)  # row 0 = Nord pour ImageOverlay PNG
    mxx, myy = np.meshgrid(mx_vec, my_vec)
    tr_dst = Transformer.from_crs("EPSG:3857", dst_crs, always_xy=True)
    sx, sy = tr_dst.transform(mxx, myy)
    return sx, sy, bounds_wgs84


def _sample_raster_band_to_grid(ds, band_idx, sx, sy, cached_rc=None):
    """Echantillonner au plus proche voisin une bande rasterio aux coordonnees (sx, sy)."""
    arr = ds.read(band_idx).astype(np.float64)
    nodata = ds.nodata
    if nodata is not None and math.isfinite(float(nodata)):
        arr[arr == float(nodata)] = np.nan
    arr[arr < -1e10] = np.nan

    sig = (ds.transform, ds.height, ds.width)
    if cached_rc is not None and cached_rc[0] == sig:
        _, rows, cols, valid = cached_rc
    else:
        rows, cols = rasterio.transform.rowcol(ds.transform, sx.ravel(), sy.ravel())
        rows = np.asarray(rows, dtype=np.int64).reshape(sx.shape)
        cols = np.asarray(cols, dtype=np.int64).reshape(sx.shape)
        valid = (rows >= 0) & (rows < ds.height) & (cols >= 0) & (cols < ds.width)
        if cached_rc is not None:
            cached_rc[:] = [sig, rows, cols, valid]

    out = np.full(sx.shape, np.nan, dtype=np.float64)
    out[valid] = arr[rows[valid], cols[valid]]
    return out


def _filter_frames_window(items, t0_utc_sec, t_end_utc_sec, pad_sec=7200):
    if t0_utc_sec is None or t_end_utc_sec is None:
        return items
    lo = t0_utc_sec - pad_sec
    hi = t_end_utc_sec + pad_sec
    kept = [it for it in items if lo <= it[0] <= hi]
    return kept


def prepare_external_radar(
    radar_path,
    basin_bounds_crs,
    crs_epsg,
    buffer_km=50.0,
    t0_utc_sec=None,
    t_end_utc_sec=None,
    out_dir=".",
    palette_mode="intensite_mmh",
    max_dim=500,
    tz_name="UTC",
    step_sec_fallback=300,
):
    """Preparer la couche radar etendue (dossier GeoTIFF/GRIB/ASC/GRD, GeoTIFF multi-bandes ou .txt) en PNG indexes."""
    if not radar_path or not os.path.exists(radar_path):
        return None

    pal_info = build_rain_palette(palette_mode)
    rel_dir = "overlays/RADAR_EXT"
    abs_dir = os.path.join(out_dir, "overlays", "RADAR_EXT")
    os.makedirs(abs_dir, exist_ok=True)
    frames_meta = []

    if os.path.isdir(radar_path):
        if rasterio is None:
            raise ImportError("rasterio requis pour lire les rasters radar")
        raster_exts = (".tif", ".tiff", ".grb", ".grib", ".grib2", ".asc", ".grd")
        rasters = sorted(
            os.path.join(radar_path, fn)
            for fn in os.listdir(radar_path)
            if fn.lower().endswith(raster_exts)
        )
        if not rasters:
            return None
        timed = []
        for idx_f, fp in enumerate(rasters):
            ts = _parse_filename_timestamp(fp, tz_name=tz_name)
            if ts is None and t0_utc_sec is not None:
                ts = int(t0_utc_sec + idx_f * step_sec_fallback)
            if ts is not None:
                timed.append((int(ts), fp))
        timed.sort(key=lambda x: x[0])
        timed = _filter_frames_window(timed, t0_utc_sec, t_end_utc_sec)
        if not timed:
            return None

        if len(timed) > 1:
            diffs = np.diff([t for t, _ in timed])
            pos_diffs = diffs[diffs > 0]
            dt_step_s = float(np.median(pos_diffs)) if len(pos_diffs) else float(step_sec_fallback)
        else:
            dt_step_s = float(step_sec_fallback)

        with rasterio.open(timed[0][1]) as ds0:
            rcrs = _crs_to_pyproj(ds0.crs, crs_epsg)
            rb = ds0.bounds
            tr_r2m = Transformer.from_crs(rcrs, "EPSG:3857", always_xy=True)
            rx_c, ry_c = tr_r2m.transform([rb.left, rb.right], [rb.bottom, rb.top])
            clip_m = (float(min(rx_c)), float(max(rx_c)), float(min(ry_c)), float(max(ry_c)))
            mx_min, mx_max, my_min, my_max = _compute_extended_mercator_bounds(
                basin_bounds_crs, crs_epsg, buffer_km=buffer_km, clip_merc_bounds=clip_m
            )
            sx, sy, bounds_wgs84 = _mercator_grid_and_wgs84(
                mx_min, mx_max, my_min, my_max, rcrs, max_dim=max_dim
            )
            unit_tag = str((ds0.tags(1) or {}).get("GRIB_UNIT") or "")

        scale_factor = (3600.0 / dt_step_s) if (palette_mode == "intensite_mmh" and "kg/(m^2)" in unit_tag and dt_step_s > 0) else 1.0
        cached_rc = [None, None, None, None]
        for fi, (ts, fp) in enumerate(timed):
            with rasterio.open(fp) as ds:
                grid = _sample_raster_band_to_grid(ds, 1, sx, sy, cached_rc=cached_rc)
                if scale_factor != 1.0:
                    grid = grid * scale_factor
            fname = f"frame_{fi:05d}.png"
            save_indexed_rain_png(grid, pal_info, os.path.join(abs_dir, fname))
            frames_meta.append({
                "idx": fi,
                "t_utc_sec": int(ts),
                "dt_iso": _epoch_to_iso(ts),
                "file": f"{rel_dir}/{fname}",
            })

    elif radar_path.lower().endswith((".tif", ".tiff")):
        if rasterio is None:
            raise ImportError("rasterio requis pour lire un GeoTIFF radar")
        with rasterio.open(radar_path) as ds:
            rcrs = _crs_to_pyproj(ds.crs, crs_epsg)
            rb = ds.bounds
            tr_r2m = Transformer.from_crs(rcrs, "EPSG:3857", always_xy=True)
            rx_c, ry_c = tr_r2m.transform([rb.left, rb.right], [rb.bottom, rb.top])
            clip_m = (float(min(rx_c)), float(max(rx_c)), float(min(ry_c)), float(max(ry_c)))
            mx_min, mx_max, my_min, my_max = _compute_extended_mercator_bounds(
                basin_bounds_crs, crs_epsg, buffer_km=buffer_km, clip_merc_bounds=clip_m
            )
            sx, sy, bounds_wgs84 = _mercator_grid_and_wgs84(
                mx_min, mx_max, my_min, my_max, rcrs, max_dim=max_dim
            )
            base_t0 = t0_utc_sec if t0_utc_sec is not None else (_parse_filename_timestamp(radar_path, tz_name) or 0)
            descs = ds.descriptions or ()
            band_items = []
            for bi in range(1, ds.count + 1):
                desc = descs[bi - 1] if bi - 1 < len(descs) else None
                ts = _parse_any_timestamp(desc, tz_name=tz_name) if desc else None
                if ts is None:
                    ts = int(base_t0 + (bi - 1) * step_sec_fallback)
                band_items.append((int(ts), bi))
            band_items = _filter_frames_window(band_items, t0_utc_sec, t_end_utc_sec)
            for fi, (ts, bi) in enumerate(band_items):
                grid = _sample_raster_band_to_grid(ds, bi, sx, sy)
                fname = f"frame_{fi:05d}.png"
                save_indexed_rain_png(grid, pal_info, os.path.join(abs_dir, fname))
                frames_meta.append({
                    "idx": fi,
                    "t_utc_sec": int(ts),
                    "dt_iso": _epoch_to_iso(ts),
                    "file": f"{rel_dir}/{fname}",
                })

    elif radar_path.lower().endswith(".txt"):
        from scipy.spatial import cKDTree

        rain_data = load_spatial_rain_txt(radar_path)
        coords = np.asarray(rain_data["coords"], dtype=np.float64)
        tr_r2m = Transformer.from_crs(f"EPSG:{int(crs_epsg)}", "EPSG:3857", always_xy=True)
        rx_c, ry_c = tr_r2m.transform(coords[:, 0], coords[:, 1])
        clip_m = (float(np.min(rx_c)), float(np.max(rx_c)), float(np.min(ry_c)), float(np.max(ry_c)))
        mx_min, mx_max, my_min, my_max = _compute_extended_mercator_bounds(
            basin_bounds_crs, crs_epsg, buffer_km=buffer_km, clip_merc_bounds=clip_m
        )
        sx, sy, bounds_wgs84 = _mercator_grid_and_wgs84(
            mx_min, mx_max, my_min, my_max, f"EPSG:{int(crs_epsg)}", max_dim=max_dim
        )
        tree = cKDTree(coords)
        dists, nn_idx = tree.query(np.column_stack([sx.ravel(), sy.ravel()]))
        # Masquer hors couverture radar (> 2x pas median du semis)
        if len(coords) > 2:
            d2, _ = tree.query(coords[: min(200, len(coords))], k=2)
            cell_res = float(np.median(d2[:, 1]))
            far_mask = (dists > max(cell_res * 1.8, 100.0)).reshape(sx.shape)
        else:
            far_mask = np.zeros(sx.shape, dtype=bool)
        nn_idx_2d = nn_idx.reshape(sx.shape)

        base_t0 = int(t0_utc_sec or 0)
        for fi, t_s in enumerate(rain_data["times_s"]):
            ts = int(round(base_t0 + float(t_s)))
            grid = rain_data["intensities_mmh"][fi][nn_idx_2d].astype(np.float64)
            grid[far_mask] = np.nan
            fname = f"frame_{fi:05d}.png"
            save_indexed_rain_png(grid, pal_info, os.path.join(abs_dir, fname))
            frames_meta.append({
                "idx": fi,
                "t_utc_sec": ts,
                "dt_iso": _epoch_to_iso(ts),
                "file": f"{rel_dir}/{fname}",
            })
    else:
        return None

    if not frames_meta:
        return None

    return {
        "title": f"{pal_info['title']} (zone +{int(round(buffer_km))} km)",
        "unit": pal_info["unit"],
        "dir": rel_dir,
        "bounds_wgs84": bounds_wgs84,
        "legend": pal_info["legend"],
        "bounds": pal_info["bounds"],
        "colors": pal_info["colors"],
        "frames": frames_meta,
    }


def _open_text_auto(path):
    """Ouvrir un fichier texte ou .gz avec repli UTF-8 / Latin-1."""
    is_gz = path.lower().endswith(".gz")
    for enc in ("utf-8-sig", "utf-8", "latin-1"):
        try:
            fh = gzip.open(path, "rt", encoding=enc, newline="") if is_gz else open(path, "r", encoding=enc, newline="")
            fh.read(1024)
            fh.seek(0)
            return fh
        except UnicodeDecodeError:
            try:
                fh.close()
            except Exception:
                pass
    return gzip.open(path, "rt", encoding="latin-1", errors="replace", newline="") if is_gz else open(
        path, "r", encoding="latin-1", errors="replace", newline=""
    )


def _pick_col(fieldnames, candidates):
    norm_map = {re.sub(r"[^a-z0-9]+", "", f.lower()): f for f in fieldnames}
    for cand in candidates:
        c_norm = re.sub(r"[^a-z0-9]+", "", cand.lower())
        if c_norm in norm_map:
            return norm_map[c_norm]
    return None


def _parse_rain_float(val):
    """Convertir une valeur pluie brute en float ou None (JAMAIS en 0 si manquant)."""
    if val is None or isinstance(val, bool):
        return None
    if isinstance(val, (int, float)):
        f = float(val)
        if not math.isfinite(f) or f < 0.0 or f <= -99.0:
            return None
        return f
    s = str(val).strip()
    if not s or s.upper() in ("NA", "NAN", "NULL", "NONE", "MQ", "N/A", "-", "--"):
        return None
    s = s.replace(",", ".")
    try:
        f = float(s)
    except ValueError:
        return None
    if not math.isfinite(f) or f < 0.0 or f <= -99.0:
        return None
    return f


def _parse_coord_float(val):
    if val is None:
        return None
    try:
        f = float(str(val).strip().replace(",", "."))
        return f if math.isfinite(f) else None
    except ValueError:
        return None


def _read_csv_gauge_source(src_cfg):
    """Lire un fichier CSV / CSV.GZ (format meteo.data.gouv.fr 6 min ou generique EDF/Netatmo)."""
    path = src_cfg["path"]
    source_tag = str(src_cfg.get("source") or "MF").strip()
    tz_name = src_cfg.get("tz", "UTC")
    rain_scale = float(src_cfg.get("rain_scale", 1.0))

    rows_out = []
    with _open_text_auto(path) as fh:
        sample = fh.read(2048)
        fh.seek(0)
        delim = ";" if sample.count(";") >= sample.count(",") else ","
        if sample.count("\t") > max(sample.count(";"), sample.count(",")):
            delim = "\t"
        reader = csv.DictReader(fh, delimiter=delim)
        fields = reader.fieldnames or []
        if not fields:
            return []

        c_ts = src_cfg.get("col_time") or _pick_col(
            fields, ["timestamp_utc", "timestamp", "AAAAMMJJHHMN", "AAAAMMJJHH", "date_utc", "datetime", "date", "time"]
        )
        c_id = src_cfg.get("col_id") or _pick_col(fields, ["id", "station_id", "NUM_POSTE", "poste", "code"])
        c_nom = src_cfg.get("col_name") or _pick_col(fields, ["nom", "name", "NOM_USUEL", "libelle", "station"])
        c_lat = src_cfg.get("col_lat") or _pick_col(fields, ["lat", "latitude", "y_wgs84"])
        c_lon = src_cfg.get("col_lon") or _pick_col(fields, ["lon", "lng", "longitude", "x_wgs84"])
        c_rain = src_cfg.get("col_rain") or _pick_col(fields, ["rain_mm", "RR", "RR1", "pluie_mm", "pluie", "rain", "val", "value"])
        if not (c_ts and c_lat and c_lon and c_rain):
            return []

        for r in reader:
            t_sec = _parse_any_timestamp(r.get(c_ts), tz_name=tz_name)
            lat = _parse_coord_float(r.get(c_lat))
            lon = _parse_coord_float(r.get(c_lon))
            if t_sec is None or lat is None or lon is None:
                continue
            sid_raw = (r.get(c_id) if c_id else None) or f"{source_tag}_{lat:.4f}_{lon:.4f}"
            nom_raw = (r.get(c_nom) if c_nom else None) or sid_raw
            rain_val = _parse_rain_float(r.get(c_rain))
            if rain_val is not None:
                rain_val = round(rain_val * rain_scale, 3)
            rows_out.append({
                "timestamp_utc": int(t_sec),
                "id": f"{source_tag}:{str(sid_raw).strip()}",
                "nom": str(nom_raw).strip(),
                "source": source_tag,
                "lat": float(lat),
                "lon": float(lon),
                "rain_mm": rain_val,
            })
    return rows_out


def _read_json_gauge_source(src_cfg):
    """Lire un fichier JSON de pluviometres (format normalise ou structure stations/measures)."""
    path = src_cfg["path"]
    source_tag = str(src_cfg.get("source") or "Netatmo").strip()
    tz_name = src_cfg.get("tz", "UTC")
    rain_scale = float(src_cfg.get("rain_scale", 1.0))

    with open(path, "r", encoding="utf-8") as fh:
        payload = json.load(fh)

    items = payload if isinstance(payload, list) else payload.get("observations") or payload.get("data") or []
    rows_out = []
    for item in items:
        if not isinstance(item, dict):
            continue
        t_raw = item.get("timestamp_utc") or item.get("timestamp") or item.get("time_utc") or item.get("date")
        t_sec = _parse_any_timestamp(t_raw, tz_name=tz_name)
        lat = _parse_coord_float(item.get("lat") if "lat" in item else item.get("latitude"))
        lon = _parse_coord_float(item.get("lon") if "lon" in item else (item.get("lng") if "lng" in item else item.get("longitude")))
        if t_sec is None or lat is None or lon is None:
            continue
        sid_raw = item.get("id") or item.get("station_id") or f"{source_tag}_{lat:.4f}_{lon:.4f}"
        nom_raw = item.get("nom") or item.get("name") or sid_raw
        src_val = str(item.get("source") or source_tag).strip()
        raw_rain = item.get("rain_mm") if "rain_mm" in item else (item.get("rain") if "rain" in item else item.get("pluie"))
        rain_val = _parse_rain_float(raw_rain)
        if rain_val is not None:
            rain_val = round(rain_val * rain_scale, 3)
        rows_out.append({
            "timestamp_utc": int(t_sec),
            "id": f"{src_val}:{str(sid_raw).strip()}",
            "nom": str(nom_raw).strip(),
            "source": src_val,
            "lat": float(lat),
            "lon": float(lon),
            "rain_mm": rain_val,
        })
    return rows_out


def filter_netatmo_qc(rows, hard_max_mm=80.0, radius_km=25.0, min_diff_mm=5.0, factor=4.0):
    """Filtrer les aberrations Netatmo (pics irrealistes ou isoles vs voisins proches)."""
    by_ts = {}
    station_coords = {}
    for row in rows:
        sid = row["id"]
        station_coords[sid] = (row["lat"], row["lon"])
        by_ts.setdefault(row["timestamp_utc"], []).append(row)

    # Precalcul des voisins <= radius_km (en degre approche, suffisant a l'echelle bassin)
    neighbors = {}
    sids = list(station_coords.keys())
    for i, sid_a in enumerate(sids):
        la, loa = station_coords[sid_a]
        cos_lat = max(0.2, math.cos(math.radians(la)))
        nbs = []
        for sid_b in sids:
            if sid_b == sid_a:
                continue
            lb, lob = station_coords[sid_b]
            d_km = math.hypot((lb - la) * 111.32, (lob - loa) * 111.32 * cos_lat)
            if d_km <= radius_km:
                nbs.append(sid_b)
        neighbors[sid_a] = nbs

    n_filtered = 0
    for ts, ts_rows in by_ts.items():
        val_map = {r["id"]: r["rain_mm"] for r in ts_rows}
        for r in ts_rows:
            if r["source"].lower() != "netatmo" or r["rain_mm"] is None:
                continue
            v = r["rain_mm"]
            if v > hard_max_mm:
                r["rain_mm"] = None
                n_filtered += 1
                continue
            nb_vals = [val_map[nb] for nb in neighbors.get(r["id"], []) if nb in val_map and val_map[nb] is not None]
            if len(nb_vals) >= 2:
                med_nb = statistics.median(nb_vals)
                max_nb = max(nb_vals)
                if med_nb <= 1.0 and v > max(min_diff_mm, max_nb * factor):
                    r["rain_mm"] = None
                    n_filtered += 1
    return n_filtered


def prepare_rain_gauges(
    pluvio_sources,
    basin_bounds_crs,
    crs_epsg,
    buffer_km=50.0,
    t0_utc_sec=None,
    t_end_utc_sec=None,
    out_dir=".",
    palette_mode="cumul_5min",
):
    """Normaliser les observations pluviometriques (MF, EDF, Netatmo, StatIC) en UTC + export JSON."""
    if not pluvio_sources:
        return None

    all_rows = []
    for src in pluvio_sources:
        cfg = {"path": src, "source": "MF"} if isinstance(src, str) else dict(src)
        path = cfg.get("path")
        if not path or not os.path.exists(path):
            continue
        low = path.lower()
        if low.endswith(".json"):
            all_rows.extend(_read_json_gauge_source(cfg))
        else:
            all_rows.extend(_read_csv_gauge_source(cfg))

    if not all_rows:
        return None

    # Filtrage spatial sur l'emprise etendue (CRS du bassin + buffer_km)
    xmin, xmax, ymin, ymax = [float(v) for v in basin_bounds_crs]
    buf_m = max(0.0, float(buffer_km)) * 1000.0
    ex0, ex1 = xmin - buf_m, xmax + buf_m
    ey0, ey1 = ymin - buf_m, ymax + buf_m

    tr_w2c = Transformer.from_crs("EPSG:4326", f"EPSG:{int(crs_epsg)}", always_xy=True)
    uniq_coords = {}
    for r in all_rows:
        uniq_coords[r["id"]] = (r["lon"], r["lat"])

    inside_ids = set()
    if uniq_coords:
        ids_list = list(uniq_coords.keys())
        xs, ys = tr_w2c.transform(
            [uniq_coords[k][0] for k in ids_list],
            [uniq_coords[k][1] for k in ids_list],
        )
        for sid, px, py in zip(ids_list, xs, ys):
            if ex0 <= px <= ex1 and ey0 <= py <= ey1:
                inside_ids.add(sid)

    pad_sec = 7200
    filtered = []
    for r in all_rows:
        if r["id"] not in inside_ids:
            continue
        if t0_utc_sec is not None and t_end_utc_sec is not None:
            if not ((t0_utc_sec - pad_sec) <= r["timestamp_utc"] <= (t_end_utc_sec + pad_sec)):
                continue
        filtered.append(r)

    if not filtered:
        return None

    n_qc = filter_netatmo_qc(filtered)

    stations_map = {}
    by_ts = {}
    for r in filtered:
        stations_map[r["id"]] = {
            "id": r["id"],
            "nom": r["nom"],
            "source": r["source"],
            "lat": round(r["lat"], 6),
            "lon": round(r["lon"], 6),
        }
        by_ts.setdefault(r["timestamp_utc"], {})[r["id"]] = r["rain_mm"]

    stations = sorted(stations_map.values(), key=lambda s: (s["source"], s["nom"], s["id"]))
    records = [
        {"t_utc_sec": int(ts), "dt_iso": _epoch_to_iso(ts), "values": by_ts[ts]}
        for ts in sorted(by_ts.keys())
    ]

    pal_info = build_rain_palette(palette_mode)
    result = {
        "title": pal_info["title"],
        "unit": pal_info["unit"],
        "bounds": pal_info["bounds"],
        "colors": pal_info["colors"],
        "legend": pal_info["legend"],
        "n_netatmo_filtered": int(n_qc),
        "stations": stations,
        "records": records,
    }

    os.makedirs(out_dir, exist_ok=True)
    idx_path = os.path.join(out_dir, "rain_obs_index.json")
    with open(idx_path, "w", encoding="utf-8") as fh:
        json.dump(result, fh, ensure_ascii=False)
    result["index_file"] = "rain_obs_index.json"
    return result


GEO_API_COMMUNES_URL = "https://geo.api.gouv.fr/communes"
DATAGOUV_MF_6MIN_DATASET_URL = "https://www.data.gouv.fr/api/1/datasets/donnees-climatologiques-de-base-6-minutes/"
INFOCLIMAT_OPENDATA_URL = "https://www.infoclimat.fr/opendata/"


def _http_get_json(url, timeout=15):
    req = urllib.request.Request(url, headers={"User-Agent": "Cartino2D/1.0"})
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        return json.loads(resp.read().decode("utf-8"))


def _http_download_file(url, dest_path, timeout=30):
    os.makedirs(os.path.dirname(dest_path), exist_ok=True)
    tmp_path = dest_path + ".tmp"
    req = urllib.request.Request(url, headers={"User-Agent": "Cartino2D/1.0"})
    with urllib.request.urlopen(req, timeout=timeout) as resp, open(tmp_path, "wb") as fh:
        shutil.copyfileobj(resp, fh)
    os.replace(tmp_path, dest_path)


def detect_departements_for_bounds(basin_bounds_crs, crs_epsg, buffer_km=50.0, timeout=10):
    """Detecter les codes departements couvrant l'emprise etendue via geo.api.gouv.fr."""
    xmin, xmax, ymin, ymax = [float(v) for v in basin_bounds_crs]
    buf_m = max(0.0, float(buffer_km)) * 1000.0
    xs_grid = np.linspace(xmin - buf_m, xmax + buf_m, 3)
    ys_grid = np.linspace(ymin - buf_m, ymax + buf_m, 3)
    gx, gy = np.meshgrid(xs_grid, ys_grid)
    tr = Transformer.from_crs(f"EPSG:{int(crs_epsg)}", "EPSG:4326", always_xy=True)
    lons, lats = tr.transform(gx.ravel(), gy.ravel())

    depts = set()
    for lon, lat in zip(lons, lats):
        url = (
            f"{GEO_API_COMMUNES_URL}?lat={float(lat):.5f}&lon={float(lon):.5f}"
            "&fields=codeDepartement&format=json&geometry=centre"
        )
        try:
            items = _http_get_json(url, timeout=timeout)
            if isinstance(items, list):
                for it in items:
                    code = str(it.get("codeDepartement") or "").strip().upper()
                    if code:
                        depts.add(code.zfill(2) if code.isdigit() and len(code) < 2 else code)
        except Exception:
            continue
    return sorted(depts)


def _match_mf_resource(res, dept_set, y_start, y_end):
    """Verifier si une ressource data.gouv.fr MF 6min couvre un departement et la plage d'annees."""
    title = str(res.get("title") or "")
    url = str(res.get("url") or res.get("latest") or "")
    fmt = str(res.get("format") or "").lower()
    if not url or not (url.lower().endswith(".csv.gz") or "csv" in fmt):
        return False

    blob = f"{title} {os.path.basename(url.split('?')[0])}"
    m_dept = re.search(
        r"(?:departement[_-]|MIN_departement[_-]|MN[_-])0*([0-9]{1,3}|2[AB])(?:[_.-]|$)",
        blob,
        re.IGNORECASE,
    )
    if not m_dept:
        return False
    dept_code = m_dept.group(1).upper()
    if dept_code.isdigit() and len(dept_code) < 2:
        dept_code = dept_code.zfill(2)
    if dept_code not in dept_set:
        return False

    # Plage d'annees (ex. 2020-2029, 2025-2026, ou latest)
    ranges = re.findall(r"(19\d{2}|20\d{2})\s*[-_]\s*(19\d{2}|20\d{2})", blob)
    if ranges:
        return any(int(r0) <= y_end and int(r1) >= y_start for r0, r1 in ranges)
    if "latest" in blob.lower():
        cur_y = datetime.now(timezone.utc).year
        return (cur_y - 2) <= y_end and y_start <= (cur_y + 1)
    years = [int(y) for y in re.findall(r"(19\d{2}|20\d{2})", blob)]
    if years:
        return min(years) <= y_end and max(years) >= y_start
    return True


def auto_download_mf_6min(
    basin_bounds_crs,
    crs_epsg,
    t0_utc_sec,
    t_end_utc_sec,
    cache_dir,
    buffer_km=50.0,
    timeout=30,
):
    """Telecharger automatiquement les CSV.GZ Meteo-France 6 min (data.gouv.fr) avec cache local."""
    if t0_utc_sec is None or t_end_utc_sec is None or not cache_dir:
        return []
    now_sec = int(datetime.now(timezone.utc).timestamp())
    if int(t0_utc_sec) > now_sec + 86400:
        print(
            f"[Python] Auto-download MF 6min ignore : date du .res ({_epoch_to_iso(t0_utc_sec)}) dans le futur.",
            flush=True,
        )
        return []

    depts = detect_departements_for_bounds(basin_bounds_crs, crs_epsg, buffer_km=buffer_km, timeout=10)
    if not depts:
        print("[Python] Auto-download MF 6min : aucun departement detecte (hors-ligne ?).", flush=True)
        return []

    dt_start = datetime.fromtimestamp(int(t0_utc_sec) - 7200, tz=timezone.utc)
    dt_end = datetime.fromtimestamp(int(t_end_utc_sec) + 7200, tz=timezone.utc)
    y_start, y_end = dt_start.year, dt_end.year
    dept_set = set(depts)

    os.makedirs(cache_dir, exist_ok=True)
    cat_path = os.path.join(cache_dir, "mf_6min_catalog.json")
    catalog = None
    now_wall = time.time()
    if os.path.exists(cat_path) and (now_wall - os.path.getmtime(cat_path)) < 86400:
        try:
            with open(cat_path, "r", encoding="utf-8") as fh:
                catalog = json.load(fh)
        except Exception:
            catalog = None

    if catalog is None:
        try:
            catalog = _http_get_json(DATAGOUV_MF_6MIN_DATASET_URL, timeout=timeout)
            with open(cat_path, "w", encoding="utf-8") as fh:
                json.dump(catalog, fh)
        except Exception as exc:
            print(f"[Python] Auto-download MF 6min impossible (catalogue data.gouv.fr) : {exc}", flush=True)
            return []

    resources = catalog.get("resources") if isinstance(catalog, dict) else []
    selected = [r for r in (resources or []) if _match_mf_resource(r, dept_set, y_start, y_end)]
    if not selected:
        print(
            f"[Python] Auto-download MF 6min : aucune archive pour dept={depts} annees={y_start}-{y_end}.",
            flush=True,
        )
        return []

    mf_dir = os.path.join(cache_dir, "mf_6min")
    os.makedirs(mf_dir, exist_ok=True)
    sources = []
    for res in selected:
        url = str(res.get("url") or res.get("latest") or "").strip()
        if not url:
            continue
        fname = os.path.basename(url.split("?")[0]) or f"mf_{hashlib.md5(url.encode('utf-8')).hexdigest()[:10]}.csv.gz"
        local_path = os.path.join(mf_dir, fname)
        is_latest = "latest" in fname.lower()
        need_dl = (not os.path.exists(local_path)) or (
            is_latest and (now_wall - os.path.getmtime(local_path)) >= 86400
        )
        if need_dl:
            try:
                print(f"[Python] Telechargement MF 6min : {fname} ...", flush=True)
                _http_download_file(url, local_path, timeout=max(timeout, 60))
            except Exception as exc:
                print(f"[Python] Echec telechargement {fname} : {exc}", flush=True)
                continue
        if os.path.exists(local_path):
            sources.append({"path": local_path, "source": "MF", "tz": "UTC"})

    if sources:
        print(
            f"[Python] MF 6min pret : {len(sources)} fichier(s) pour dept={','.join(depts)} ({y_start}-{y_end})",
            flush=True,
        )
    return sources


def auto_download_infoclimat_stations(
    basin_bounds_crs,
    crs_epsg,
    t0_utc_sec,
    t_end_utc_sec,
    api_key,
    cache_dir,
    buffer_km=50.0,
    timeout=20,
):
    """Telecharger les stations Infoclimat (StatIC) si une cle API est fournie."""
    token = str(api_key or "").strip()
    if not token or t0_utc_sec is None or t_end_utc_sec is None or not cache_dir:
        return []
    now_sec = int(datetime.now(timezone.utc).timestamp())
    if int(t0_utc_sec) > now_sec + 86400:
        return []

    mx_min, mx_max, my_min, my_max = _compute_extended_mercator_bounds(
        basin_bounds_crs, crs_epsg, buffer_km=buffer_km
    )
    tr_wgs = Transformer.from_crs("EPSG:3857", "EPSG:4326", always_xy=True)
    lons, lats = tr_wgs.transform([mx_min, mx_max], [my_min, my_max])
    lat_s, lat_n = float(lats[0]), float(lats[1])
    lon_w, lon_e = float(lons[0]), float(lons[1])

    dt0 = datetime.fromtimestamp(int(t0_utc_sec) - 3600, tz=timezone.utc)
    dt1 = datetime.fromtimestamp(int(t_end_utc_sec) + 3600, tz=timezone.utc)
    s_str = dt0.strftime("%Y-%m-%d %H:%M:%S")
    e_str = dt1.strftime("%Y-%m-%d %H:%M:%S")

    key_hash = hashlib.md5(
        f"{lat_s:.3f}_{lon_w:.3f}_{lat_n:.3f}_{lon_e:.3f}_{s_str}_{e_str}".encode("utf-8")
    ).hexdigest()[:12]
    ic_dir = os.path.join(cache_dir, "infoclimat")
    os.makedirs(ic_dir, exist_ok=True)
    out_json = os.path.join(ic_dir, f"static_{key_hash}.json")

    if not os.path.exists(out_json):
        qs = (
            f"?version=2&method=get&format=json"
            f"&start={urllib.parse.quote(s_str)}&end={urllib.parse.quote(e_str)}"
            f"&bounds={lat_s:.4f},{lon_w:.4f},{lat_n:.4f},{lon_e:.4f}"
            f"&token={urllib.parse.quote(token)}"
        )
        try:
            payload = _http_get_json(INFOCLIMAT_OPENDATA_URL + qs, timeout=timeout)
        except Exception as exc:
            print(f"[Python] Auto-download Infoclimat ignore : {exc}", flush=True)
            return []

        norm_rows = []
        stations_meta = payload.get("stations") if isinstance(payload, dict) else {}
        hourly_map = payload.get("hourly") if isinstance(payload, dict) else {}
        if isinstance(hourly_map, dict) and isinstance(stations_meta, dict):
            for sid, obs_list in hourly_map.items():
                meta = stations_meta.get(sid) or {}
                lat = _parse_coord_float(meta.get("latitude") or meta.get("lat"))
                lon = _parse_coord_float(meta.get("longitude") or meta.get("lon"))
                if lat is None or lon is None or not isinstance(obs_list, list):
                    continue
                nom = str(meta.get("name") or meta.get("nom") or sid)
                for ob in obs_list:
                    if not isinstance(ob, dict):
                        continue
                    t_sec = _parse_any_timestamp(ob.get("dh_utc") or ob.get("timestamp"), tz_name="UTC")
                    if t_sec is None:
                        continue
                    r_val = _parse_rain_float(
                        ob.get("pluie_1h") if "pluie_1h" in ob else ob.get("pluie")
                    )
                    norm_rows.append({
                        "timestamp_utc": t_sec,
                        "id": str(sid),
                        "nom": nom,
                        "source": "StatIC",
                        "lat": lat,
                        "lon": lon,
                        "rain_mm": r_val,
                    })
        with open(out_json, "w", encoding="utf-8") as fh:
            json.dump(norm_rows, fh, ensure_ascii=False)

    return [{"path": out_json, "source": "StatIC", "tz": "UTC"}]
