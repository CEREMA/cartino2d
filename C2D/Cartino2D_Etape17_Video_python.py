"""Pure-Python (no-QGIS) headless frame renderer for Cartino2D Etape 17."""

from concurrent.futures import ProcessPoolExecutor
import io
import json
import math
import os
import re
import struct
import sys
import urllib.request
import xml.etree.ElementTree as ET
from datetime import datetime, timedelta

import matplotlib
matplotlib.use("Agg")
import matplotlib.colors as mcolors
import matplotlib.image as mpimg
import matplotlib.patches as mpatches
from matplotlib.legend_handler import HandlerTuple
from matplotlib.path import Path as MplPath
import matplotlib.pyplot as plt
import matplotlib.tri as mtri
import numpy as np


DATE_FORMATS = ("%Y-%m-%d", "%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d")
TIME_FORMATS = ("%H:%M:%S", "%H:%M", "%Hh%M", "%Hh%M:%S")
DATETIME_FORMATS = [
    f"{df} {tf}" for df in DATE_FORMATS for tf in TIME_FORMATS
] + [
    "%Y-%m-%dT%H:%M:%S",
    "%Y-%m-%dT%H:%M",
]


def _read_fortran_record(fh):
    """Read one big-endian Fortran unformatted sequential record."""
    head = fh.read(4)
    if not head:
        return None
    if len(head) < 4:
        raise EOFError("En-tete Fortran tronque.")
    (size,) = struct.unpack(">i", head)
    payload = fh.read(size)
    if len(payload) < size:
        raise EOFError("Corps de record Fortran tronque.")
    tail = fh.read(4)
    if len(tail) < 4:
        raise EOFError("Pied de record Fortran tronque.")
    return payload


def read_serafin_header(fh):
    """Read Serafin (.res/.slf) header and return mesh + variable metadata."""
    title_raw = _read_fortran_record(fh)
    if title_raw is None:
        raise ValueError("Fichier Serafin vide.")
    title = title_raw.decode("latin-1", errors="ignore").strip()

    nbv1, nbv2 = struct.unpack(">2i", _read_fortran_record(fh))
    nbv = nbv1 + nbv2

    var_names = []
    for _ in range(nbv):
        raw = _read_fortran_record(fh).decode("latin-1", errors="ignore")
        var_names.append(raw[:16].strip())

    iparam = struct.unpack(">10i", _read_fortran_record(fh))
    t0_file = None
    if iparam[9] == 1:
        y, m, d, hh, mm, ss = struct.unpack(">6i", _read_fortran_record(fh))
        try:
            t0_file = datetime(y, m, d, hh, mm, ss)
        except ValueError:
            t0_file = None

    nelem, npoin, ndp, _ = struct.unpack(">4i", _read_fortran_record(fh))
    ikle_raw = _read_fortran_record(fh)
    ikle = np.frombuffer(ikle_raw, dtype=">i4").reshape((nelem, ndp)) - 1
    _ = _read_fortran_record(fh)  # ipobo

    x_raw = _read_fortran_record(fh)
    y_raw = _read_fortran_record(fh)
    float_dtype = ">f8" if len(x_raw) == npoin * 8 else ">f4"
    x = np.frombuffer(x_raw, dtype=float_dtype).astype(np.float64)
    y = np.frombuffer(y_raw, dtype=float_dtype).astype(np.float64)

    return {
        "title": title,
        "var_names": var_names,
        "t0": t0_file,
        "nelem": nelem,
        "npoin": npoin,
        "ndp": ndp,
        "ikle": ikle[:, :3],
        "x": x,
        "y": y,
        "float_dtype": float_dtype,
    }


def get_serafin_layout(fh, header, max_frames=None):
    """Return (data_start, frame_bytes, n_frames) for random-access Serafin reading."""
    data_start = fh.tell()
    fsize = 8 if header["float_dtype"] == ">f8" else 4
    frame_bytes = (8 + fsize) + len(header["var_names"]) * (8 + header["npoin"] * fsize)
    fh.seek(0, os.SEEK_END)
    file_end = fh.tell()
    n_frames = max(1, (file_end - data_start) // frame_bytes)
    if max_frames:
        n_frames = min(n_frames, int(max_frames))
    fh.seek(data_start)
    return data_start, frame_bytes, n_frames


def read_serafin_frame_at(fh, data_start, frame_bytes, header, frame_idx, needed_vars):
    """Seek directly to frame_idx and read only t_sec + requested variable records."""
    nbv = len(header["var_names"])
    fdtype = header["float_dtype"]
    fsize = 8 if fdtype == ">f8" else 4
    var_rec_bytes = 8 + header["npoin"] * fsize
    needed = set(needed_vars)

    fh.seek(data_start + int(frame_idx) * frame_bytes)
    t_raw = _read_fortran_record(fh)
    if t_raw is None:
        return None, {}
    t_sec = float(np.frombuffer(t_raw, dtype=fdtype)[0])
    values = {}
    for v_idx in range(nbv):
        if v_idx in needed:
            rec = _read_fortran_record(fh)
            if rec is None:
                return None, {}
            values[v_idx] = np.frombuffer(rec, dtype=fdtype).astype(np.float64)
        else:
            fh.seek(var_rec_bytes, os.SEEK_CUR)
    return t_sec, values


def read_serafin_end_time(fh, header, max_frames=None):
    """Seek to the last (or max_frames-th) Serafin frame to read end time in seconds."""
    data_start, frame_bytes, n_frames = get_serafin_layout(fh, header, max_frames=max_frames)
    fh.seek(data_start + (n_frames - 1) * frame_bytes)
    t_raw = _read_fortran_record(fh)
    fh.seek(data_start)
    if t_raw is None:
        return 3600.0
    return float(np.frombuffer(t_raw, dtype=header["float_dtype"])[0])


def iter_serafin_frames(fh, header, var_indices, max_frames=None):
    """Yield (time_sec, {var_idx: ndarray}) for each timestep in Serafin file."""
    nbv = len(header["var_names"])
    fdtype = header["float_dtype"]
    frame_idx = 0
    needed = set(var_indices)

    while True:
        t_raw = _read_fortran_record(fh)
        if t_raw is None:
            break
        t_sec = float(np.frombuffer(t_raw, dtype=fdtype)[0])
        values = {}
        for v_idx in range(nbv):
            rec = _read_fortran_record(fh)
            if rec is None:
                return
            if v_idx in needed:
                values[v_idx] = np.frombuffer(rec, dtype=fdtype).astype(np.float64)
        yield t_sec, values
        frame_idx += 1
        if max_frames and frame_idx >= int(max_frames):
            break


def _norm_var_name(name):
    return re.sub(r"[^a-z0-9]+", " ", str(name).lower()).strip()


def try_match_variable_index(var_names, candidates):
    """Return first matching variable index among candidates, ignoring punctuation/spaces."""
    avail_raw = [v.strip().lower() for v in var_names]
    avail_norm = [_norm_var_name(v) for v in var_names]
    for target in candidates:
        t_low = target.strip().lower()
        for idx, name_l in enumerate(avail_raw):
            if name_l == t_low:
                return idx
        t_norm = _norm_var_name(target)
        for idx, name_n in enumerate(avail_norm):
            if name_n == t_norm:
                return idx
        for idx, name_l in enumerate(avail_raw):
            if t_low in name_l:
                return idx
        for idx, name_n in enumerate(avail_norm):
            if t_norm and t_norm in name_n:
                return idx
    return None


def sample_raster_at_points(raster_path, xs, ys):
    """Sample band 1 of a GeoTIFF/GPKG/VRT raster at (xs, ys) coordinates."""
    if not raster_path:
        return None
    if not os.path.exists(raster_path):
        raise FileNotFoundError(f"Raster introuvable : {raster_path}")

    try:
        import rasterio
        from rasterio.windows import from_bounds

        with rasterio.open(raster_path) as src:
            win = from_bounds(
                float(xs.min()) - 10.0,
                float(ys.min()) - 10.0,
                float(xs.max()) + 10.0,
                float(ys.max()) + 10.0,
                transform=src.transform,
            )
            win = win.round_offsets().round_lengths()
            col_off = max(0, int(win.col_off))
            row_off = max(0, int(win.row_off))
            col_end = min(src.width, int(win.col_off + win.width))
            row_end = min(src.height, int(win.row_off + win.height))
            sub_win = rasterio.windows.Window(
                col_off, row_off, max(1, col_end - col_off), max(1, row_end - row_off)
            )
            arr = src.read(1, window=sub_win).astype(np.float64)
            tr = src.window_transform(sub_win)
            inv = ~tr
            cols_f, rows_f = inv * (xs, ys)
            cols = np.rint(cols_f).astype(np.int64)
            rows = np.rint(rows_f).astype(np.int64)
            out = np.full(len(xs), np.nan, dtype=np.float64)
            in_b = (rows >= 0) & (rows < arr.shape[0]) & (cols >= 0) & (cols < arr.shape[1])
            out[in_b] = arr[rows[in_b], cols[in_b]]
            nodata = src.nodata
            if nodata is not None:
                out[out == nodata] = np.nan
            out[np.abs(out) > 1e20] = np.nan
            return out
    except ImportError:
        pass

    from osgeo import gdal

    ds = gdal.Open(raster_path, gdal.GA_ReadOnly)
    if ds is None:
        raise RuntimeError(f"Impossible d'ouvrir le raster : {raster_path}")
    gt = ds.GetGeoTransform()
    inv_gt = gdal.InvGeoTransform(gt)
    band = ds.GetRasterBand(1)
    nodata = band.GetNoDataValue()

    cols_f = inv_gt[0] + inv_gt[1] * xs + inv_gt[2] * ys
    rows_f = inv_gt[3] + inv_gt[4] * xs + inv_gt[5] * ys
    cols_all = np.rint(cols_f).astype(np.int64)
    rows_all = np.rint(rows_f).astype(np.int64)

    c0 = max(0, int(cols_all.min()) - 2)
    r0 = max(0, int(rows_all.min()) - 2)
    c1 = min(ds.RasterXSize, int(cols_all.max()) + 3)
    r1 = min(ds.RasterYSize, int(rows_all.max()) + 3)
    w = max(1, c1 - c0)
    h = max(1, r1 - r0)
    arr = band.ReadAsArray(c0, r0, w, h).astype(np.float64)

    cols = cols_all - c0
    rows = rows_all - r0
    out = np.full(len(xs), np.nan, dtype=np.float64)
    in_b = (rows >= 0) & (rows < h) & (cols >= 0) & (cols < w)
    out[in_b] = arr[rows[in_b], cols[in_b]]
    if nodata is not None:
        out[out == nodata] = np.nan
    out[np.abs(out) > 1e20] = np.nan
    return out


def compute_barycentric_weights(x_nodes, y_nodes, ikle, valid_tris, xx_valid, yy_valid):
    """Compute triangle vertex indices and barycentric weights for exact linear TIN interpolation."""
    tris = ikle[valid_tris]
    n0, n1, n2 = tris[:, 0], tris[:, 1], tris[:, 2]
    x0, y0 = x_nodes[n0], y_nodes[n0]
    x1, y1 = x_nodes[n1], y_nodes[n1]
    x2, y2 = x_nodes[n2], y_nodes[n2]

    det = (y1 - y2) * (x0 - x2) + (x2 - x1) * (y0 - y2)
    safe_det = np.where(np.abs(det) < 1e-18, 1.0, det)
    w0 = ((y1 - y2) * (xx_valid - x2) + (x2 - x1) * (yy_valid - y2)) / safe_det
    w1 = ((y2 - y0) * (xx_valid - x2) + (x0 - x2) * (yy_valid - y2)) / safe_det
    w2 = 1.0 - w0 - w1

    w0 = np.clip(w0, 0.0, 1.0)
    w1 = np.clip(w1, 0.0, 1.0)
    w2 = np.clip(w2, 0.0, 1.0)
    w_sum = w0 + w1 + w2
    w_sum = np.where(w_sum <= 0.0, 1.0, w_sum)
    return n0, n1, n2, (w0 / w_sum), (w1 / w_sum), (w2 / w_sum)


def interp_nodal(node_vals, n0, n1, n2, w0, w1, w2):
    """Evaluate linear barycentric interpolation of a nodal array on valid pixels."""
    return w0 * node_vals[n0] + w1 * node_vals[n1] + w2 * node_vals[n2]


def apply_etape8_antihole(sampled, z_clean, hole_mask, fs_vals=None, bottom_vals=None):
    """Recompute water depth inside dug-hole mask as min(depth, max(FS - z_clean, 0))."""
    active = hole_mask & np.isfinite(z_clean)
    if not np.any(active):
        return sampled
    if fs_vals is None:
        if bottom_vals is None:
            return sampled
        fs_vals = bottom_vals + sampled
    out = sampled.copy()
    h_recomputed = np.maximum(0.0, fs_vals[active] - z_clean[active])
    out[active] = np.minimum(sampled[active], h_recomputed)
    return out


def heal_oh_z_clean(z_clean, bot0, xx_valid, yy_valid, oh_pts, oh_buf_m):
    """Fill dug OH pits in z_clean/bot0 using median elevation of surrounding natural terrain ring."""
    if z_clean is not None:
        z_out = z_clean.copy()
    elif bot0 is not None:
        z_out = bot0.copy()
    else:
        return None, 0
    if len(oh_pts) == 0:
        return z_out, 0

    r_in2 = float(oh_buf_m) ** 2
    r_out = float(oh_buf_m) + 15.0
    r_out2 = r_out ** 2
    all_oh_mask = build_oh_mask(xx_valid, yy_valid, oh_pts, oh_buf_m)
    n_healed = 0
    for ox, oy in oh_pts:
        box = (np.abs(xx_valid - ox) <= r_out) & (np.abs(yy_valid - oy) <= r_out)
        if not np.any(box):
            continue
        dx = xx_valid[box] - ox
        dy = yy_valid[box] - oy
        d2 = dx * dx + dy * dy
        pit_sub = d2 <= r_in2
        ring_sub = (~all_oh_mask[box]) & (d2 > r_in2) & (d2 <= r_out2)
        if np.any(pit_sub) and np.any(ring_sub):
            z_ring_vals = z_out[box][ring_sub]
            if not np.any(np.isfinite(z_ring_vals)):
                continue
            z_rim = float(np.nanmedian(z_ring_vals))
            if np.isfinite(z_rim):
                pit_vals = z_out[box][pit_sub]
                need_sub = pit_sub.copy()
                need_sub[pit_sub] = (~np.isfinite(pit_vals)) | (pit_vals < (z_rim - 1.5))
                if np.any(need_sub):
                    z_out[np.flatnonzero(box)[need_sub]] = z_rim
                    n_healed += 1
    return z_out, n_healed


def match_variable_index(var_names, target_name):
    """Find variable index matching target_name (exact then substring, case-insensitive)."""
    if not target_name:
        return 0
    t_low = target_name.strip().lower()
    for idx, name in enumerate(var_names):
        if name.strip().lower() == t_low:
            return idx
    for idx, name in enumerate(var_names):
        if t_low in name.strip().lower():
            return idx
    raise KeyError(
        f"Variable '{target_name}' absente du .res. Disponibles: {var_names}"
    )


def _hex_to_rgba(hex_color, alpha_255):
    rgb = mcolors.to_rgb(hex_color)
    return (rgb[0], rgb[1], rgb[2], max(0.0, min(1.0, float(alpha_255) / 255.0)))


def parse_qml_colormap(qml_path):
    """Parse QGIS .qml colorrampshader into finite-bound cmap, norm, and legend."""
    root = ET.parse(qml_path).getroot()
    items = []
    for elem in root.findall(".//colorrampshader/item"):
        val_str = elem.attrib.get("value")
        color_str = elem.attrib.get("color", "#000000")
        alpha_str = elem.attrib.get("alpha", "255")
        label_str = elem.attrib.get("label", val_str or "")
        if val_str is None:
            continue
        items.append(
            {
                "value": float(val_str),
                "rgba": _hex_to_rgba(color_str, float(alpha_str)),
                "alpha": int(float(alpha_str)),
                "label": label_str,
            }
        )

    if not items:
        raise ValueError(f"Aucune classe <item> trouvee dans le QML : {qml_path}")

    items.sort(key=lambda it: it["value"])
    transparent_vals = [
        it["value"] for it in items if it["alpha"] == 0 and math.isfinite(it["value"])
    ]
    min_visible = max(transparent_vals) if transparent_vals else 0.0

    visible_items = [it for it in items if it["alpha"] > 0]
    if not visible_items:
        raise ValueError(f"Aucune classe visible (alpha > 0) dans : {qml_path}")

    legend_title = items[0]["label"] if items[0]["alpha"] == 0 else os.path.basename(qml_path)

    # Split finite upper-bound bins from any trailing 'inf' bin (handled by set_over)
    finite_items = [it for it in visible_items if math.isfinite(it["value"])]
    inf_items = [it for it in visible_items if not math.isfinite(it["value"])]

    if not finite_items:
        raise ValueError(f"Aucune borne finie dans le QML : {qml_path}")

    clean_bounds = [min_visible]
    clean_colors = []
    for it in finite_items:
        if it["value"] > clean_bounds[-1]:
            clean_bounds.append(it["value"])
            clean_colors.append(it["rgba"])

    over_color = inf_items[-1]["rgba"] if inf_items else clean_colors[-1]

    cmap = mcolors.ListedColormap(clean_colors)
    cmap.set_under((0.0, 0.0, 0.0, 0.0))
    cmap.set_over(over_color)
    cmap.set_bad((0.0, 0.0, 0.0, 0.0))
    norm = mcolors.BoundaryNorm(clean_bounds, cmap.N, clip=False)

    legend_entries = [(it["rgba"], it["label"]) for it in visible_items]
    return {
        "cmap": cmap,
        "norm": norm,
        "min_visible": float(min_visible),
        "legend_title": legend_title,
        "legend_entries": legend_entries,
    }


def parse_datetime_value(date_val, heure_val=None, format_dt=None):
    """Parse date (+ optional time) into naive Python datetime."""
    if isinstance(date_val, datetime) and heure_val is None:
        return date_val.replace(tzinfo=None)

    d_str = "" if date_val is None else str(date_val).strip()
    h_str = "" if heure_val is None else str(heure_val).strip()
    if d_str.upper() in ("NULL", "NONE", "NAN"):
        d_str = ""
    if h_str.upper() in ("NULL", "NONE", "NAN"):
        h_str = ""

    combined = f"{d_str} {h_str}".strip() if h_str else d_str
    if not combined:
        return None

    if format_dt:
        return datetime.strptime(combined, format_dt)

    try:
        return datetime.fromisoformat(combined.replace("Z", "")).replace(tzinfo=None)
    except ValueError:
        pass

    for fmt in DATETIME_FORMATS:
        try:
            return datetime.strptime(combined, fmt)
        except ValueError:
            continue

    for df in DATE_FORMATS:
        try:
            return datetime.strptime(combined, df)
        except ValueError:
            continue

    raise ValueError(f"Impossible de parser la date/heure : '{combined}'")


def _extract_polygon_rings(geom):
    """Extract list of (exterior_coords, [hole_coords...]) from Shapely/OGR geometry."""
    polygons = []
    if hasattr(geom, "geom_type"):
        gtype = geom.geom_type
        if gtype == "Polygon":
            ext = np.asarray(geom.exterior.coords, dtype=np.float64)[:, :2]
            holes = [np.asarray(r.coords, dtype=np.float64)[:, :2] for r in geom.interiors]
            polygons.append((ext, holes))
        elif gtype == "MultiPolygon":
            for part in geom.geoms:
                ext = np.asarray(part.exterior.coords, dtype=np.float64)[:, :2]
                holes = [np.asarray(r.coords, dtype=np.float64)[:, :2] for r in part.interiors]
                polygons.append((ext, holes))
        return polygons
    return polygons


def load_valid_zone_polygons(path):
    """Load Step_Cartino2d_2_Valid_Calcul (.gpkg/.shp) polygons as [(ext, holes), ...]."""
    if not path:
        return []
    if not os.path.exists(path):
        raise FileNotFoundError(f"Couche zone valide introuvable : {path}")

    try:
        import geopandas as gpd

        gdf = gpd.read_file(path)
        polys = []
        for geom in gdf.geometry:
            if geom is not None and not geom.is_empty:
                polys.extend(_extract_polygon_rings(geom))
        if polys:
            return polys
    except ImportError:
        pass

    try:
        import shapefile

        if path.lower().endswith(".shp"):
            sf = shapefile.Reader(path)
            polys = []
            for shp in sf.shapes():
                pts = np.asarray(shp.points, dtype=np.float64)
                if len(pts) < 3:
                    continue
                parts = list(shp.parts) + [len(pts)]
                for i in range(len(parts) - 1):
                    ring = pts[parts[i] : parts[i + 1], :2]
                    if len(ring) >= 3:
                        polys.append((ring, []))
            if polys:
                return polys
    except ImportError:
        pass

    from osgeo import ogr

    ds = ogr.Open(path)
    if ds is None:
        raise RuntimeError(f"Impossible d'ouvrir la zone valide : {path}")
    lyr = ds.GetLayer(0)
    polys = []
    for feat in lyr:
        geom = feat.GetGeometryRef()
        if geom is None:
            continue
        gname = geom.GetGeometryName().upper()
        geoms = [geom] if "POLYGON" == gname else [geom.GetGeometryRef(i) for i in range(geom.GetGeometryCount())]
        for g in geoms:
            if g is None or g.GetGeometryCount() == 0:
                continue
            ext_ring = g.GetGeometryRef(0)
            ext = np.asarray(ext_ring.GetPoints(), dtype=np.float64)[:, :2]
            holes = [
                np.asarray(g.GetGeometryRef(r).GetPoints(), dtype=np.float64)[:, :2]
                for r in range(1, g.GetGeometryCount())
            ]
            polys.append((ext, holes))
    return polys


def compute_zone_bounds(polygons, margin_ratio=0.02):
    """Compute tight (xmin, xmax, ymin, ymax) from valid zone polygons."""
    all_pts = np.vstack([ext for ext, _ in polygons])
    xmin, ymin = all_pts.min(axis=0)
    xmax, ymax = all_pts.max(axis=0)
    dx = max(xmax - xmin, 1.0)
    dy = max(ymax - ymin, 1.0)
    return (
        float(xmin - margin_ratio * dx),
        float(xmax + margin_ratio * dx),
        float(ymin - margin_ratio * dy),
        float(ymax + margin_ratio * dy),
    )


def build_zone_mask(polygons, xx, yy):
    """Return boolean mask of pixels inside valid_zone polygons (respecting holes)."""
    if not polygons:
        return np.ones(xx.shape, dtype=bool)
    pts = np.column_stack((xx.ravel(), yy.ravel()))
    inside = np.zeros(len(pts), dtype=bool)
    for ext, holes in polygons:
        poly_mask = MplPath(ext).contains_points(pts)
        for hole in holes:
            poly_mask &= ~MplPath(hole).contains_points(pts)
        inside |= poly_mask
    return inside.reshape(xx.shape)


def _read_vector_points_and_attrs(path, col_date, col_heure):
    """Read point coordinates and date/time attributes via geopandas, pyshp, or ogr."""
    try:
        import geopandas as gpd

        gdf = gpd.read_file(path)
        records = []
        for _, row in gdf.iterrows():
            geom = row.geometry
            if geom is None or geom.is_empty:
                continue
            pt = geom if geom.geom_type == "Point" else geom.representative_point()
            d_val = row[col_date]
            h_val = row[col_heure] if col_heure else None
            records.append((pt.x, pt.y, d_val, h_val))
        return records
    except ImportError:
        pass

    try:
        import shapefile

        sf = shapefile.Reader(path)
        fields = [f[0] for f in sf.fields[1:]]
        idx_d = fields.index(col_date)
        idx_h = fields.index(col_heure) if col_heure else None
        records = []
        for sr in sf.iterShapeRecords():
            pts = sr.shape.points
            if not pts:
                continue
            x_pt, y_pt = pts[0][0], pts[0][1]
            d_val = sr.record[idx_d]
            h_val = sr.record[idx_h] if idx_h is not None else None
            records.append((x_pt, y_pt, d_val, h_val))
        return records
    except ImportError:
        pass

    from osgeo import ogr

    ds = ogr.Open(path)
    if ds is None:
        raise RuntimeError(f"Impossible d'ouvrir la couche : {path}")
    lyr = ds.GetLayer(0)
    records = []
    for feat in lyr:
        geom = feat.GetGeometryRef()
        if geom is None:
            continue
        pt = geom.Centroid()
        d_val = feat.GetField(col_date)
        h_val = feat.GetField(col_heure) if col_heure else None
        records.append((pt.GetX(), pt.GetY(), d_val, h_val))
    return records


def filter_points_in_polygons(xs, ys, dts, polygons):
    """Filter (xs, ys, dts) keeping only points strictly inside polygons."""
    if not polygons or len(xs) == 0:
        return xs, ys, dts
    mask = build_zone_mask(polygons, xs, ys)
    return xs[mask], ys[mask], [dt for dt, m in zip(dts, mask) if m]


def load_temporal_layers(layers_cfg, polygons=None):
    """Load temporal layers into arrays of (x, y, datetime) records clipped to polygons."""
    loaded = []
    for entry in layers_cfg or []:
        path = entry["path"]
        raw_records = _read_vector_points_and_attrs(
            path, entry["col_date"], entry.get("col_heure")
        )
        fmt = entry.get("format_dt")
        xs, ys, dts = [], [], []
        for x_pt, y_pt, d_val, h_val in raw_records:
            dt = parse_datetime_value(d_val, h_val, fmt)
            if dt is not None:
                xs.append(x_pt)
                ys.append(y_pt)
                dts.append(dt)

        xs_arr = np.array(xs, dtype=np.float64)
        ys_arr = np.array(ys, dtype=np.float64)
        xs_arr, ys_arr, dts = filter_points_in_polygons(xs_arr, ys_arr, dts, polygons)

        fenetre_min = float(entry.get("fenetre_min", 30))
        loaded.append(
            {
                "nom": entry.get("nom") or os.path.basename(path),
                "xs": xs_arr,
                "ys": ys_arr,
                "dts": dts,
                "mode": entry.get("mode", "rouge_puis_vert"),
                "fenetre_min": fenetre_min,
                "fenetre_sec": fenetre_min * 60.0,
            }
        )
    return loaded


def split_layer_points(layer_item, current_dt):
    """Return {'primary': (N,2), 'secondary': (M,2)} arrays for current_dt."""
    empty = np.empty((0, 2), dtype=np.float64)
    dts = layer_item["dts"]
    if not dts:
        return {"primary": empty, "secondary": empty}

    mode = layer_item["mode"]
    sec = layer_item["fenetre_sec"]
    elapsed = np.array([(current_dt - dt).total_seconds() for dt in dts], dtype=np.float64)

    if mode == "rouge_puis_vert":
        mask_red = (elapsed >= 0.0) & (elapsed < sec)
        mask_green = elapsed >= sec
        pts_red = np.column_stack((layer_item["xs"][mask_red], layer_item["ys"][mask_red])) if np.any(mask_red) else empty
        pts_green = np.column_stack((layer_item["xs"][mask_green], layer_item["ys"][mask_green])) if np.any(mask_green) else empty
        return {"primary": pts_red, "secondary": pts_green}

    if mode == "cumulatif":
        mask = elapsed >= 0.0
    elif mode == "fenetre":
        mask = np.abs(elapsed) <= sec
    else:
        raise ValueError(f"Mode temporel inconnu : {mode}")

    pts = np.column_stack((layer_item["xs"][mask], layer_item["ys"][mask])) if np.any(mask) else empty
    return {"primary": pts, "secondary": empty}


def load_point_coords(path):
    """Load point coordinates (N, 2) from .shp or .gpkg via geopandas, pyshp, or ogr."""
    if not path:
        return np.empty((0, 2), dtype=np.float64)
    if not os.path.exists(path):
        raise FileNotFoundError(f"Couche points introuvable : {path}")

    try:
        import geopandas as gpd

        gdf = gpd.read_file(path)
        pts = []
        for geom in gdf.geometry:
            if geom is None or geom.is_empty:
                continue
            pt = geom if geom.geom_type == "Point" else geom.representative_point()
            pts.append((pt.x, pt.y))
        return np.asarray(pts, dtype=np.float64) if pts else np.empty((0, 2), dtype=np.float64)
    except ImportError:
        pass

    try:
        import shapefile

        if path.lower().endswith(".shp"):
            sf = shapefile.Reader(path)
            pts = [sr.points[0][:2] for sr in sf.shapes() if sr.points]
            return np.asarray(pts, dtype=np.float64) if pts else np.empty((0, 2), dtype=np.float64)
    except ImportError:
        pass

    from osgeo import ogr

    ds = ogr.Open(path)
    if ds is None:
        raise RuntimeError(f"Impossible d'ouvrir la couche points : {path}")
    lyr = ds.GetLayer(0)
    pts = []
    for feat in lyr:
        geom = feat.GetGeometryRef()
        if geom is None:
            continue
        pt = geom.Centroid()
        pts.append((pt.GetX(), pt.GetY()))
    return np.asarray(pts, dtype=np.float64) if pts else np.empty((0, 2), dtype=np.float64)


def build_oh_mask(xx_valid, yy_valid, oh_pts, buf_m):
    """Return boolean mask on valid pixels within buf_m of any OuvHydrau point."""
    if len(oh_pts) == 0 or buf_m <= 0:
        return np.zeros(len(xx_valid), dtype=bool)
    r2 = float(buf_m) ** 2
    mask = np.zeros(len(xx_valid), dtype=bool)
    chunk = 250
    for i in range(0, len(oh_pts), chunk):
        pts_c = oh_pts[i : i + chunk]
        dx = xx_valid[:, None] - pts_c[None, :, 0]
        dy = yy_valid[:, None] - pts_c[None, :, 1]
        mask |= np.any((dx * dx + dy * dy) <= r2, axis=1)
    return mask


def get_raster_resolution_m(raster_path):
    """Return min(dx, dy) pixel resolution in meters of a GDAL raster, or None on error."""
    if not raster_path or not os.path.exists(raster_path):
        return None
    try:
        from osgeo import gdal
        ds = gdal.Open(raster_path)
        if ds is None:
            return None
        gt = ds.GetGeoTransform()
        rx = abs(float(gt[1]))
        ry = abs(float(gt[5]))
        ds = None
        if rx > 0.0 and ry > 0.0:
            return min(rx, ry)
    except Exception:
        return None
    return None


def build_grid_lookup(tri, bounds, polygons=None, max_dim=1200, res_m=None, max_pixels=36000000):
    """Precompute pixel-to-triangle lookup, valid-zone mask, and pixel coords."""
    xmin, xmax, ymin, ymax = bounds
    dx = max(xmax - xmin, 1.0)
    dy = max(ymax - ymin, 1.0)
    if res_m is not None and float(res_m) > 0.0:
        eff_res = max(1.0, float(res_m))
        nx = max(200, int(round(dx / eff_res)))
        ny = max(200, int(round(dy / eff_res)))
        if nx * ny > int(max_pixels):
            scale = math.sqrt(float(max_pixels) / float(nx * ny))
            nx = max(200, int(round(nx * scale)))
            ny = max(200, int(round(ny * scale)))
            print(
                f"[Python] Avertissement resolution cappee a {nx}x{ny} px ({dx/nx:.2f} m/px)",
                flush=True,
            )
    elif dx >= dy:
        nx = int(max_dim)
        ny = max(200, int(round(max_dim * dy / dx)))
    else:
        ny = int(max_dim)
        nx = max(200, int(round(max_dim * dx / dy)))

    xs = np.linspace(xmin, xmax, nx)
    ys = np.linspace(ymin, ymax, ny)
    xx, yy = np.meshgrid(xs, ys)
    tri_idx = tri.get_trifinder()(xx, yy)
    in_zone = build_zone_mask(polygons, xx, yy)
    valid_mask = (tri_idx >= 0) & in_zone
    return tri_idx, valid_mask, in_zone, xx[valid_mask], yy[valid_mask]


def _box_blur_1d(arr, radius, axis):
    """Fast 1D box blur along axis using cumulative sums."""
    if radius <= 0 or arr.shape[axis] <= 1:
        return arr
    pad_w = [(0, 0)] * arr.ndim
    pad_w[axis] = (radius, radius)
    padded = np.pad(arr, pad_w, mode="edge")
    zero_shape = list(padded.shape)
    zero_shape[axis] = 1
    cs = np.concatenate(
        [np.zeros(zero_shape, dtype=np.float64), np.cumsum(padded, axis=axis, dtype=np.float64)],
        axis=axis,
    )
    n = arr.shape[axis]
    sl_hi = [slice(None)] * arr.ndim
    sl_lo = [slice(None)] * arr.ndim
    sl_hi[axis] = slice(2 * radius + 1, 2 * radius + 1 + n)
    sl_lo[axis] = slice(0, n)
    return (cs[tuple(sl_hi)] - cs[tuple(sl_lo)]) / float(2 * radius + 1)


def box_blur_2d(arr, radius, passes=3):
    """Approximate Gaussian blur on 2D or (H, W, C) array without scipy."""
    if radius <= 0:
        return arr.astype(np.float32)
    out = arr.astype(np.float64, copy=True)
    for _ in range(max(1, int(passes))):
        out = _box_blur_1d(out, radius, axis=0)
        out = _box_blur_1d(out, radius, axis=1)
    return out.astype(np.float32)


def build_outer_shadow_rgba(in_zone, radius=14, offset_xy=(7, -7), max_alpha=0.40):
    """Build soft drop shadow outside the valid-zone polygon (transparent inside)."""
    h, w = in_zone.shape
    scale = max(h, w) / 1200.0
    rad = max(4, int(round(radius * scale)))
    src = in_zone.astype(np.float32)
    shifted = np.zeros((h, w), dtype=np.float32)
    ox = int(round(offset_xy[0] * scale))
    oy = int(round(offset_xy[1] * scale))
    if offset_xy[0] != 0 and ox == 0:
        ox = 1 if offset_xy[0] > 0 else -1
    if offset_xy[1] != 0 and oy == 0:
        oy = 1 if offset_xy[1] > 0 else -1
    x_src = slice(max(0, -ox), min(w, w - ox))
    x_dst = slice(max(0, ox), min(w, w + ox))
    y_src = slice(max(0, -oy), min(h, h - oy))
    y_dst = slice(max(0, oy), min(h, h + oy))
    shifted[y_dst, x_dst] = src[y_src, x_src]

    blurred = box_blur_2d(shifted, radius=rad, passes=3)
    peak = float(blurred.max())
    if peak > 0:
        blurred = blurred / peak
    alpha = np.where(in_zone, 0.0, np.clip(blurred * max_alpha, 0.0, 1.0))

    rgba = np.zeros((h, w, 4), dtype=np.float32)
    rgba[..., 0] = 0.10
    rgba[..., 1] = 0.10
    rgba[..., 2] = 0.10
    rgba[..., 3] = alpha
    return rgba


def _transform_points_to_wgs84(xs, ys, crs_epsg):
    """Transform 2D coordinate arrays from EPSG:crs_epsg to WGS84 (lon, lat)."""
    if int(crs_epsg) == 4326:
        return xs, ys
    try:
        from pyproj import Transformer

        tr = Transformer.from_crs(f"EPSG:{int(crs_epsg)}", "EPSG:4326", always_xy=True)
        return tr.transform(xs, ys)
    except ImportError:
        pass

    from osgeo import osr

    src_srs = osr.SpatialReference()
    src_srs.ImportFromEPSG(int(crs_epsg))
    dst_srs = osr.SpatialReference()
    dst_srs.ImportFromEPSG(4326)
    if hasattr(osr, "OAMS_TRADITIONAL_GIS_ORDER"):
        src_srs.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
        dst_srs.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    ct = osr.CoordinateTransformation(src_srs, dst_srs)
    pts = np.column_stack((xs.ravel(), ys.ravel()))
    out = np.array([ct.TransformPoint(float(x), float(y))[:2] for x, y in pts], dtype=np.float64)
    return out[:, 0].reshape(xs.shape), out[:, 1].reshape(ys.shape)


def _lonlat_to_tile_xy(lon, lat, zoom):
    """Convert WGS84 lon/lat arrays to fractional WebMercator tile coordinates."""
    lat_c = np.clip(lat, -85.05112878, 85.05112878)
    n = 2.0 ** zoom
    xt = (lon + 180.0) / 360.0 * n
    lat_r = np.radians(lat_c)
    yt = (1.0 - np.log(np.tan(lat_r) + 1.0 / np.cos(lat_r)) / math.pi) / 2.0 * n
    return xt, yt


def _decode_image_bytes(data, is_jpeg=False):
    """Decode PNG or JPEG bytes into float32 (H, W, 3) array in [0, 1]."""
    try:
        from PIL import Image

        with Image.open(io.BytesIO(data)) as im:
            return np.asarray(im.convert("RGB"), dtype=np.float32) / 255.0
    except ImportError:
        fmt = "jpg" if is_jpeg else "png"
        arr = mpimg.imread(io.BytesIO(data), format=fmt)
        if arr.dtype == np.uint8:
            arr = arr.astype(np.float32) / 255.0
        else:
            arr = arr.astype(np.float32)
        if arr.ndim == 2:
            arr = np.stack([arr] * 3, axis=-1)
        return arr[..., :3]


def _fetch_web_basemap_rgb(bounds, grid_shape, crs_epsg, source_name):
    """Fetch WMTS/XYZ tiles (IGN Ortho 20cm, Ortho, Plan IGN, or OSM) over bounds as (H, W, 3)."""
    xmin, xmax, ymin, ymax = bounds
    corners_x = np.array([xmin, xmax, xmin, xmax], dtype=np.float64)
    corners_y = np.array([ymin, ymax, ymin, ymax], dtype=np.float64)
    lons, lats = _transform_points_to_wgs84(corners_x, corners_y, crs_epsg)
    lon_min, lon_max = float(lons.min()), float(lons.max())
    lat_min, lat_max = float(lats.min()), float(lats.max())

    chosen = None
    for z in range(17, 10, -1):
        xt, yt = _lonlat_to_tile_xy(
            np.array([lon_min, lon_max]), np.array([lat_max, lat_min]), z
        )
        tx0, tx1 = int(math.floor(xt[0])), int(math.floor(xt[1]))
        ty0, ty1 = int(math.floor(yt[0])), int(math.floor(yt[1]))
        n_tiles = (tx1 - tx0 + 1) * (ty1 - ty0 + 1)
        if n_tiles <= 36 or z == 11:
            chosen = (z, tx0, tx1, ty0, ty1)
            break

    z, tx0, tx1, ty0, ty1 = chosen
    urls = {
        "ign_ortho_hr": "https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=HR.ORTHOIMAGERY.ORTHOPHOTOS&STYLE=normal&TILEMATRIXSET=PM&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}&FORMAT=image/jpeg",
        "ign_ortho": "https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=ORTHOIMAGERY.ORTHOPHOTOS&STYLE=normal&TILEMATRIXSET=PM&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}&FORMAT=image/jpeg",
        "ign_plan": "https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&TILEMATRIXSET=PM&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}&FORMAT=image/png",
        "osm": "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
    }
    tpl = urls[source_name]
    is_jpeg = "jpeg" in tpl.lower()

    nx_tiles = tx1 - tx0 + 1
    ny_tiles = ty1 - ty0 + 1
    mosaic = np.ones((ny_tiles * 256, nx_tiles * 256, 3), dtype=np.float32)

    for ty in range(ty0, ty1 + 1):
        for tx in range(tx0, tx1 + 1):
            url = tpl.format(z=z, x=tx, y=ty)
            req = urllib.request.Request(url, headers={"User-Agent": "Cartino2D-Video/1.0"})
            with urllib.request.urlopen(req, timeout=5.0) as resp:
                data = resp.read()
            tile_arr = _decode_image_bytes(data, is_jpeg=is_jpeg)
            r0 = (ty - ty0) * 256
            c0 = (tx - tx0) * 256
            mosaic[r0 : r0 + 256, c0 : c0 + 256, :3] = tile_arr[..., :3]

    # Sample mosaic at target grid via coarse-grid coordinate transform (fast even with osr)
    h, w = grid_shape
    step_c = max(1, min(h, w) // 48)
    xs_c = np.linspace(xmin, xmax, max(8, w // step_c))
    ys_c = np.linspace(ymin, ymax, max(8, h // step_c))
    xx_c, yy_c = np.meshgrid(xs_c, ys_c)
    lon_c, lat_c = _transform_points_to_wgs84(xx_c, yy_c, crs_epsg)
    xt_c, yt_c = _lonlat_to_tile_xy(lon_c, lat_c, z)

    # Bilinear interpolation of fractional tile coords to full (h, w)
    u_c = (xt_c - tx0) * 256.0
    v_c = (yt_c - ty0) * 256.0
    iy = np.linspace(0, u_c.shape[0] - 1, h)
    ix = np.linspace(0, u_c.shape[1] - 1, w)
    iy0 = np.floor(iy).astype(np.int64)
    ix0 = np.floor(ix).astype(np.int64)
    iy1 = np.minimum(iy0 + 1, u_c.shape[0] - 1)
    ix1 = np.minimum(ix0 + 1, u_c.shape[1] - 1)
    fy = (iy - iy0)[:, None]
    fx = (ix - ix0)[None, :]

    px_x = (
        (1 - fy) * ((1 - fx) * u_c[np.ix_(iy0, ix0)] + fx * u_c[np.ix_(iy0, ix1)])
        + fy * ((1 - fx) * u_c[np.ix_(iy1, ix0)] + fx * u_c[np.ix_(iy1, ix1)])
    )
    px_y = (
        (1 - fy) * ((1 - fx) * v_c[np.ix_(iy0, ix0)] + fx * v_c[np.ix_(iy0, ix1)])
        + fy * ((1 - fx) * v_c[np.ix_(iy1, ix0)] + fx * v_c[np.ix_(iy1, ix1)])
    )
    col_idx = np.clip(np.rint(px_x).astype(np.int64), 0, mosaic.shape[1] - 1)
    row_idx = np.clip(np.rint(px_y).astype(np.int64), 0, mosaic.shape[0] - 1)
    return mosaic[row_idx, col_idx]


def _read_local_basemap_rgb(raster_path, bounds, grid_shape):
    """Read a local GeoTIFF/VRT basemap resampled onto grid_shape over bounds."""
    xmin, xmax, ymin, ymax = bounds
    h, w = grid_shape
    xs = np.linspace(xmin, xmax, w)
    ys = np.linspace(ymin, ymax, h)
    xx, yy = np.meshgrid(xs, ys)

    try:
        import rasterio
        from rasterio.windows import from_bounds

        with rasterio.open(raster_path) as src:
            win = from_bounds(xmin, ymin, xmax, ymax, transform=src.transform)
            win = win.round_offsets().round_lengths()
            c0 = max(0, int(win.col_off))
            r0 = max(0, int(win.row_off))
            c1 = min(src.width, int(win.col_off + win.width))
            r1 = min(src.height, int(win.row_off + win.height))
            sub_win = rasterio.windows.Window(c0, r0, max(1, c1 - c0), max(1, r1 - r0))
            n_bands = min(3, src.count)
            arr = src.read(list(range(1, n_bands + 1)), window=sub_win)
            tr = src.window_transform(sub_win)
            cols_f, rows_f = (~tr) * (xx, yy)
            cols = np.clip(np.rint(cols_f).astype(np.int64), 0, arr.shape[2] - 1)
            rows = np.clip(np.rint(rows_f).astype(np.int64), 0, arr.shape[1] - 1)
            sampled = arr[:, rows, cols].transpose(1, 2, 0).astype(np.float32)
            if sampled.shape[2] == 1:
                sampled = np.repeat(sampled, 3, axis=2)
            if sampled.max() > 1.5:
                sampled = np.clip(sampled / 255.0, 0.0, 1.0)
            return sampled
    except ImportError:
        pass

    from osgeo import gdal

    ds = gdal.Open(raster_path, gdal.GA_ReadOnly)
    if ds is None:
        raise RuntimeError(f"Impossible d'ouvrir le fond de carte : {raster_path}")
    gt = ds.GetGeoTransform()
    inv_gt = gdal.InvGeoTransform(gt)
    cols_f = inv_gt[0] + inv_gt[1] * xx + inv_gt[2] * yy
    rows_f = inv_gt[3] + inv_gt[4] * xx + inv_gt[5] * yy
    cols_all = np.rint(cols_f).astype(np.int64)
    rows_all = np.rint(rows_f).astype(np.int64)
    c0 = max(0, int(cols_all.min()) - 2)
    r0 = max(0, int(rows_all.min()) - 2)
    c1 = min(ds.RasterXSize, int(cols_all.max()) + 3)
    r1 = min(ds.RasterYSize, int(rows_all.max()) + 3)
    rw = max(1, c1 - c0)
    rh = max(1, r1 - r0)
    n_bands = min(3, ds.RasterCount)
    bands = [ds.GetRasterBand(b + 1).ReadAsArray(c0, r0, rw, rh).astype(np.float32) for b in range(n_bands)]
    cols = np.clip(cols_all - c0, 0, rw - 1)
    rows = np.clip(rows_all - r0, 0, rh - 1)
    sampled = np.stack([b[rows, cols] for b in bands], axis=-1)
    if sampled.shape[2] == 1:
        sampled = np.repeat(sampled, 3, axis=2)
    if sampled.max() > 1.5:
        sampled = np.clip(sampled / 255.0, 0.0, 1.0)
    return sampled


def build_hillshade_factor(z_grid, dx_px, dy_px, z_factor=3.5, azimuth=315.0, altitude=35.0):
    """Compute an exaggerated 2D terrain hillshade multiplier in [0.55, 1.10]."""
    filled = z_grid.astype(np.float64, copy=True)
    nan_mask = ~np.isfinite(filled)
    if np.all(nan_mask):
        return np.ones(z_grid.shape, dtype=np.float32)
    if np.any(nan_mask):
        filled[nan_mask] = float(np.nanmedian(filled))
    gy, gx = np.gradient(filled, dy_px, dx_px)
    zf = float(z_factor)
    gx *= zf
    gy *= zf
    slope = np.arctan(np.hypot(gx, gy))
    aspect = np.arctan2(-gx, gy)
    az = math.radians(azimuth)
    alt = math.radians(altitude)
    hs = math.sin(alt) * np.cos(slope) + math.cos(alt) * np.sin(slope) * np.cos(az - aspect)
    hs = np.clip(hs, 0.0, 1.0)
    return (0.55 + 0.55 * hs).astype(np.float32)


def build_hillshade_rgb(z_grid, dx_px, dy_px, z_factor=3.5):
    """Compute a soft neutral-grey terrain hillshade RGB (H, W, 3) from elevation grid."""
    filled = z_grid.astype(np.float64, copy=True)
    nan_mask = ~np.isfinite(filled)
    if np.all(nan_mask):
        return np.full(z_grid.shape + (3,), 0.90, dtype=np.float32)
    if np.any(nan_mask):
        filled[nan_mask] = float(np.nanmedian(filled))
    gy, gx = np.gradient(filled, dy_px, dx_px)
    zf = float(z_factor)
    gx *= zf
    gy *= zf
    slope = np.arctan(np.hypot(gx, gy))
    aspect = np.arctan2(-gx, gy)
    az = math.radians(315.0)
    alt = math.radians(35.0)
    hs = math.sin(alt) * np.cos(slope) + math.cos(alt) * np.sin(slope) * np.cos(az - aspect)
    hs = np.clip(hs, 0.0, 1.0)
    grey = np.clip(0.55 + 0.40 * hs, 0.0, 1.0).astype(np.float32)
    return np.stack([grey, grey, grey], axis=-1)


def build_basemap_rgba(
    bounds, in_zone, valid_mask, z_clean, crs_epsg,
    source="auto", fond_carte_file=None, blur_radius=2, alpha=0.55,
    hillshade_z_factor=3.5, z_hillshade=None
):
    """Build blurred grayscale basemap RGBA multiplied by exaggerated MNT hillshade inside in_zone."""
    if source == "none" and not fond_carte_file:
        return None

    h, w = in_zone.shape
    rgb = None
    used_source = None
    z_hs = z_hillshade if z_hillshade is not None else z_clean

    if fond_carte_file:
        try:
            rgb = _read_local_basemap_rgb(fond_carte_file, bounds, (h, w))
            used_source = os.path.basename(fond_carte_file)
        except Exception as exc:
            print(f"[Python] Avertissement fond local : {exc}", flush=True)

    if rgb is None and source in ("auto", "ign_ortho", "ign_ortho_hr", "ign_plan", "osm"):
        if source == "auto":
            try_order = ["ign_ortho_hr", "ign_ortho", "ign_plan", "osm"]
        elif source == "ign_ortho":
            try_order = ["ign_ortho_hr", "ign_ortho"]
        else:
            try_order = [source]
        for web_src in try_order:
            try:
                rgb = _fetch_web_basemap_rgb(bounds, (h, w), crs_epsg, web_src)
                used_source = web_src
                break
            except Exception as exc:
                print(f"[Python] Fond '{web_src}' indisponible ({exc})", flush=True)

    if rgb is None and z_hs is not None and source in ("auto", "hillshade"):
        xmin, xmax, ymin, ymax = bounds
        z_grid = np.full((h, w), np.nan, dtype=np.float64)
        z_grid[valid_mask] = z_hs
        zf = float(hillshade_z_factor) if float(hillshade_z_factor) > 0.0 else 3.5
        rgb = build_hillshade_rgb(z_grid, (xmax - xmin) / max(w, 1), (ymax - ymin) / max(h, 1), z_factor=zf)
        used_source = "hillshade_mnt"

    if rgb is None:
        return None

    # Convert to lightened grayscale (gris et blanc) then lightly blur
    luma = 0.299 * rgb[..., 0] + 0.587 * rgb[..., 1] + 0.114 * rgb[..., 2]
    grey = np.clip(0.82 * luma + 0.18, 0.0, 1.0)
    rgb = np.stack([grey, grey, grey], axis=-1)
    if blur_radius > 0:
        rgb = box_blur_2d(rgb, radius=int(blur_radius), passes=2)

    hs_tag = ""
    if z_hs is not None and float(hillshade_z_factor) > 0.0 and used_source != "hillshade_mnt":
        xmin, xmax, ymin, ymax = bounds
        z_grid = np.full((h, w), np.nan, dtype=np.float64)
        z_grid[valid_mask] = z_hs
        hs_mult = build_hillshade_factor(
            z_grid,
            (xmax - xmin) / max(w, 1),
            (ymax - ymin) / max(h, 1),
            z_factor=float(hillshade_z_factor),
        )
        rgb = np.clip(rgb * hs_mult[..., None], 0.0, 1.0)
        hs_tag = f" + hillshade_3D (z={hillshade_z_factor})"

    rgba = np.zeros((h, w, 4), dtype=np.float32)
    rgba[..., :3] = np.clip(rgb, 0.0, 1.0)
    rgba[..., 3] = np.where(in_zone, float(alpha), 0.0)
    print(f"[Python] Fond de carte actif : {used_source}{hs_tag} (flou={blur_radius}px)", flush=True)
    return rgba


def draw_scale_bar(ax, xmin, xmax, ymin, ymax):
    """Draw a clean metric scale bar in the bottom-left corner."""
    width = xmax - xmin
    height = ymax - ymin
    target = width * 0.2
    mag = 10 ** int(np.floor(np.log10(max(target, 1.0))))
    bar_len = min((1, 2, 5, 10), key=lambda m: abs(m * mag - target)) * mag

    x0 = xmin + 0.04 * width
    y0 = ymin + 0.04 * height
    ax.plot([x0, x0 + bar_len], [y0, y0], color="black", linewidth=2.5, zorder=10)
    label = f"{int(bar_len)} m" if bar_len < 1000 else f"{bar_len / 1000:g} km"
    ax.text(
        x0 + bar_len / 2.0,
        y0 + 0.015 * height,
        label,
        ha="center",
        va="bottom",
        fontsize=8,
        fontweight="bold",
        bbox=dict(boxstyle="round,pad=0.15", facecolor="white", alpha=0.8, edgecolor="none"),
        zorder=10,
    )


def _parse_float_tokens(line):
    """Split a line on whitespace, commas, or semicolons into floats."""
    return [float(tok) for tok in line.replace(",", " ").replace(";", " ").split()]


def load_spatial_rain_txt(path):
    """Parse Cartino2D spatial (#Pluie spatialisee) or uniform (t rr) rainfall .txt."""
    if not path:
        return None
    if not os.path.exists(path):
        raise FileNotFoundError(f"Fichier pluie introuvable : {path}")

    with open(path, "r", encoding="utf-8", errors="ignore") as fh:
        lines = [ln.strip() for ln in fh if ln.strip() and not ln.strip().startswith("#")]

    if len(lines) < 2:
        raise ValueError(f"Fichier pluie trop court : {path}")

    is_spatial = False
    n_pts = 1
    coords_arr = None
    if "," in lines[0]:
        parts0 = [p.strip() for p in lines[0].split(",") if p.strip()]
        if len(parts0) == 2:
            try:
                cand_pts = int(parts0[0])
                cand_steps = int(parts0[1])
                if cand_pts >= 1 and cand_steps >= 1 and len(lines) > 1 + cand_pts:
                    is_spatial = True
                    n_pts = cand_pts
            except ValueError:
                is_spatial = False

    if is_spatial:
        coords = []
        for i in range(1, 1 + n_pts):
            x_str, y_str = lines[i].split(",")[:2]
            coords.append((float(x_str), float(y_str)))
        coords_arr = np.asarray(coords, dtype=np.float64)
        data_lines = lines[1 + n_pts :]
    else:
        data_lines = lines

    t_list = []
    rr_rows = []
    for ln in data_lines:
        try:
            vals = _parse_float_tokens(ln)
        except ValueError:
            continue
        if len(vals) >= 1 + n_pts:
            t_list.append(vals[0])
            rr_rows.append(vals[1 : 1 + n_pts])

    if not t_list:
        raise ValueError(f"Aucune donnee de pluie lisible dans : {path}")

    t_sec = np.asarray(t_list, dtype=np.float64)
    rr_mm = np.asarray(rr_rows, dtype=np.float64)
    dt_rain_sec = float(np.median(np.diff(t_sec))) if len(t_sec) > 1 else 900.0
    if dt_rain_sec <= 0:
        dt_rain_sec = 900.0

    mean_raw_mm = rr_mm.mean(axis=1)
    cum_raw_mm = np.cumsum(mean_raw_mm)
    int_mmh = rr_mm * (3600.0 / dt_rain_sec)
    return {
        "is_spatial": is_spatial,
        "n_pts": n_pts,
        "n_steps": len(t_sec),
        "coords": coords_arr,
        "t_sec": t_sec,
        "dt_rain_sec": dt_rain_sec,
        "rr_mm": rr_mm,
        "mean_raw_mm": mean_raw_mm,
        "cum_raw_mm": cum_raw_mm,
        "int_mmh": int_mmh,
    }


def build_rain_cell_lookup(rain_coords, bounds, inset_shape):
    """Precompute nearest rainfall grid point index for each inset pixel."""
    if rain_coords is None:
        return np.zeros(inset_shape, dtype=np.int64)
    xmin, xmax, ymin, ymax = bounds
    ny, nx = inset_shape
    xs = np.linspace(xmin, xmax, nx)
    ys = np.linspace(ymin, ymax, ny)
    xx, yy = np.meshgrid(xs, ys)
    dx = xx[..., None] - rain_coords[None, None, :, 0]
    dy = yy[..., None] - rain_coords[None, None, :, 1]
    return np.argmin(dx * dx + dy * dy, axis=2)


def build_meteo_france_style(mode):
    """Build discrete Meteo-France (ANTILOPE/COMEPHORE) cmap and BoundaryNorm."""
    if mode == "acc":
        bounds = [1, 5, 10, 20, 30, 50, 75, 100, 150, 200, 300]
        colors = [
            "#C6E2FF", "#7FBFFF", "#3385FF", "#66CC66", "#1A9850",
            "#FFFF00", "#FFA500", "#FF4500", "#CC0000", "#990099",
        ]
        min_visible = 1.0
        title = "ACC RUNOFF (mm)"
    elif mode == "runoff_step":
        bounds = [0.1, 0.5, 1, 2, 5, 10, 15, 20, 30, 40, 50]
        colors = [
            "#C6E2FF", "#7FBFFF", "#3385FF", "#66CC66", "#1A9850",
            "#FFFF00", "#FFA500", "#FF4500", "#CC0000", "#990099",
        ]
        min_visible = 0.1
        title = "RUNOFF (mm/pas)"
    else:
        bounds = [0.1, 0.5, 1, 2, 4, 7, 12, 20, 35, 60, 100, 150]
        colors = [
            "#C6E2FF", "#7FBFFF", "#3385FF", "#66CC66", "#1A9850", "#99CC00",
            "#FFFF00", "#FFA500", "#FF4500", "#CC0000", "#990099",
        ]
        min_visible = 0.1
        title = "Pluie brute (mm/h)"

    cmap = mcolors.ListedColormap(colors)
    cmap.set_under((0.0, 0.0, 0.0, 0.0))
    cmap.set_over("#FF99FF")
    cmap.set_bad((0.0, 0.0, 0.0, 0.0))
    norm = mcolors.BoundaryNorm(bounds, cmap.N, clip=False)
    return {
        "cmap": cmap,
        "norm": norm,
        "bounds": bounds,
        "min_visible": min_visible,
        "title": title,
    }


def _add_runoff_inset(fig, pos, cax_pos, bounds, grid_shape, polygons, mf_style):
    """Create a compact inset map with discrete Meteo-France palette and colorbar."""
    xmin, xmax, ymin, ymax = bounds
    ax_in = fig.add_axes(pos)
    ax_in.set_facecolor((1.0, 1.0, 1.0, 0.92))
    im_in = ax_in.imshow(
        np.full(grid_shape, np.nan, dtype=np.float32),
        origin="lower",
        extent=[xmin, xmax, ymin, ymax],
        cmap=mf_style["cmap"],
        norm=mf_style["norm"],
        alpha=0.80,
        interpolation="nearest",
        zorder=2,
    )
    for ext, _ in polygons or []:
        ax_in.plot(ext[:, 0], ext[:, 1], color="#555555", linewidth=0.5, zorder=3)
    ax_in.set_xlim(xmin, xmax)
    ax_in.set_ylim(ymin, ymax)
    ax_in.set_aspect("equal", adjustable="box")
    ax_in.set_anchor("E")
    ax_in.set_xticks([])
    ax_in.set_yticks([])
    ax_in.set_title(mf_style["title"], fontsize=8, fontweight="bold", pad=2)
    for spine in ax_in.spines.values():
        spine.set_edgecolor("#888888")
        spine.set_linewidth(0.7)

    cax = fig.add_axes(cax_pos)
    cb = fig.colorbar(
        im_in,
        cax=cax,
        ticks=mf_style["bounds"],
        spacing="uniform",
        extend="max",
    )
    cb.ax.set_yticklabels([f"{b:g}" for b in mf_style["bounds"]])
    cb.ax.tick_params(labelsize=6, length=2, pad=1)
    return im_in


def _add_hyeto_inset(fig, pos, rain_data, t_end_h=None, hyeto_t_h=None, hyeto_inst_net=None):
    """Create inverted-bar hyetograph (cyan raw rain, magenta net rain + cumulated curves)."""
    ax_h = fig.add_axes(pos)
    ax_h.set_facecolor("white")
    ax_c = ax_h.twinx()

    max_raw_bar = 1.0
    max_cum = 10.0
    max_t_h = max(1.0, float(t_end_h)) if t_end_h else 1.0

    if rain_data is not None and len(rain_data["t_sec"]) > 0:
        t_h = rain_data["t_sec"] / 3600.0
        dt_h = rain_data["dt_rain_sec"] / 3600.0
        if t_end_h is not None:
            mask = t_h <= (t_end_h + dt_h)
        else:
            mask = np.ones(len(t_h), dtype=bool)
        t_h_w = t_h[mask]
        raw_w = rain_data["mean_raw_mm"][mask] * (3600.0 / rain_data["dt_rain_sec"])
        cum_w = rain_data["cum_raw_mm"][mask]

        if len(t_h_w) > 0:
            ax_h.bar(
                t_h_w,
                raw_w,
                width=dt_h * 0.90,
                color="#00D8FF",
                alpha=0.80,
                label="Pluie brute (mm/h)",
                zorder=2,
            )
            ax_c.plot(
                t_h_w,
                cum_w,
                color="#0099CC",
                linewidth=1.3,
                label="Cumul brut",
                zorder=4,
            )
            max_raw_bar = max(1.0, float(raw_w.max()) * 1.25)
            max_cum = max(5.0, float(cum_w.max()) * 1.18)
            if not t_end_h:
                max_t_h = max(1.0, float(t_h_w[-1]))

    net_bars = []
    if hyeto_t_h is not None and hyeto_inst_net is not None and len(hyeto_t_h) > 0:
        dt_net = (
            float(np.median(np.diff(hyeto_t_h)))
            if len(hyeto_t_h) > 1
            else (rain_data["dt_rain_sec"] / 3600.0 if rain_data else 0.25)
        )
        bars = ax_h.bar(
            hyeto_t_h,
            hyeto_inst_net,
            width=max(dt_net * 0.92, 0.02),
            color="#A020F0",
            alpha=0.82,
            zorder=3,
        )
        for b in bars:
            b.set_visible(False)
        net_bars = list(bars)
        max_raw_bar = max(max_raw_bar, float(np.max(hyeto_inst_net)) * 1.25)

    (line_cum_net,) = ax_c.plot(
        [], [], color="#7A1FA2", linewidth=1.4, label="Cumul net", zorder=5
    )
    cursor = ax_h.axvline(0.0, color="#E31A1C", linewidth=1.2, zorder=6)

    ax_h.set_xlim(0.0, max_t_h)
    ax_h.set_ylim(max_raw_bar, 0.0)
    ax_c.set_ylim(0.0, max_cum)
    ax_h.set_xlabel("Temps (h)", fontsize=6, labelpad=1)
    ax_h.set_ylabel("Intensite (mm/h)", fontsize=6, labelpad=1)
    ax_c.set_ylabel("Cumul (mm)", fontsize=6, labelpad=1)
    ax_h.tick_params(labelsize=6, length=2, pad=1)
    ax_c.tick_params(labelsize=6, length=2, pad=1)
    ax_h.set_title("Hyetogramme (Brut vs Net)", fontsize=7.5, fontweight="bold", pad=2)
    ax_h.grid(True, linestyle=":", alpha=0.4, linewidth=0.5)

    h1, l1 = ax_h.get_legend_handles_labels()
    h1.append(mpatches.Patch(facecolor="#A020F0", alpha=0.82))
    l1.append("Pluie nette (mm/h)")
    h2, l2 = ax_c.get_legend_handles_labels()
    ax_h.legend(
        h1 + h2,
        l1 + l2,
        loc="lower right",
        fontsize=5.0,
        ncol=1,
        frameon=True,
        framealpha=0.88,
        borderpad=0.25,
        handlelength=1.2,
    )

    return {
        "ax_h": ax_h,
        "ax_c": ax_c,
        "net_bars": net_bars,
        "line_cum_net": line_cum_net,
        "cursor": cursor,
        "fixed_t_max": t_end_h is not None or rain_data is not None,
    }


def _build_occupancy_grid(in_zone, grid_n=100, pad_cells=3):
    """Downsample in_zone to (grid_n, grid_n), dilate by pad_cells, and reserve scale bar."""
    h, w = in_zone.shape
    occ = np.zeros((grid_n, grid_n), dtype=bool)
    y_edges = np.linspace(0, h, grid_n + 1, dtype=int)
    x_edges = np.linspace(0, w, grid_n + 1, dtype=int)
    for gy in range(grid_n):
        y0, y1 = y_edges[gy], max(y_edges[gy] + 1, y_edges[gy + 1])
        for gx in range(grid_n):
            x0, x1 = x_edges[gx], max(x_edges[gx] + 1, x_edges[gx + 1])
            if np.any(in_zone[y0:y1, x0:x1]):
                occ[gy, gx] = True

    if pad_cells > 0:
        dilated = occ.copy()
        for dy in range(-pad_cells, pad_cells + 1):
            for dx in range(-pad_cells, pad_cells + 1):
                if dy * dy + dx * dx > pad_cells * pad_cells:
                    continue
                ys_s = slice(max(0, -dy), min(grid_n, grid_n - dy))
                ys_d = slice(max(0, dy), min(grid_n, grid_n + dy))
                xs_s = slice(max(0, -dx), min(grid_n, grid_n - dx))
                xs_d = slice(max(0, dx), min(grid_n, grid_n + dx))
                dilated[ys_d, xs_d] |= occ[ys_s, xs_s]
        occ = dilated

    # Reserve bottom-left corner for scale bar
    occ[: int(round(0.13 * grid_n)), : int(round(0.28 * grid_n))] = True
    return occ


def _find_free_pocket(occ, w_norm, h_norm, prefer="top_right"):
    """Find best zero-overlap rectangle (x0, y0, w, h) in [0, 1]^2, or None."""
    g = occ.shape[0]
    pw = max(2, int(math.ceil(w_norm * g)))
    ph = max(2, int(math.ceil(h_norm * g)))
    if pw >= g - 2 or ph >= g - 2:
        return None

    sat = np.zeros((g + 1, g + 1), dtype=np.int32)
    sat[1:, 1:] = np.cumsum(np.cumsum(occ.astype(np.int32), axis=0), axis=1)

    best_score = -1e9
    best_rect = None
    step = 2
    for gy0 in range(1, g - ph - 1, step):
        gy1 = gy0 + ph
        cy = (gy0 + gy1) / (2.0 * g)
        for gx0 in range(1, g - pw - 1, step):
            gx1 = gx0 + pw
            hits = sat[gy1, gx1] - sat[gy0, gx1] - sat[gy1, gx0] + sat[gy0, gx0]
            if hits > 0:
                continue
            cx = (gx0 + gx1) / (2.0 * g)
            if prefer == "top_right":
                score = 2.0 * cx + 2.2 * cy
            elif prefer == "bottom_right":
                score = 2.0 * cx + 2.0 * (1.0 - cy)
            else:
                score = abs(cx - 0.5) + abs(cy - 0.5) + 0.5 * cx
            if score > best_score:
                best_score = score
                best_rect = (gx0 / g, gy0 / g, pw / g, ph / g)

    if best_rect is not None:
        x0, y0, rw, rh = best_rect
        pad = 2
        ix0 = max(0, int(math.floor(x0 * g)) - pad)
        iy0 = max(0, int(math.floor(y0 * g)) - pad)
        ix1 = min(g, int(math.ceil((x0 + rw) * g)) + pad)
        iy1 = min(g, int(math.ceil((y0 + rh) * g)) + pad)
        occ[iy0:iy1, ix0:ix1] = True
    return best_rect


def plan_auto_layout(
    in_zone, map_aspect, has_legend, middle_mode, bottom_mode,
    n_legend_items=10, target_fig_w=None, target_fig_h=None, panel_box=None,
    allow_legend_in_map=False
):
    """Place legend and insets into empty pockets of in_zone or optimal exterior strip."""
    fixed_canvas = (target_fig_w is not None) and (target_fig_h is not None)
    if panel_box is None:
        panel_box = (0.02, 0.98, 0.895, 0.03)
    p_left, p_right, p_top, p_bot = panel_box

    if fixed_canvas:
        fig_w = float(target_fig_w)
        fig_h = float(target_fig_h)
        map_w_est = (p_right - p_left) * fig_w
        map_h_est = (p_top - p_bot) * fig_h
    else:
        map_h_est = 7.6
        map_w_est = max(4.8, min(11.4, map_h_est * map_aspect))

    # Normalized target sizes inside the map box [0..1, 0..1]
    # Keep hyetograph full-size while making runoff/rain insets compact for max main-map zoom
    leg_h_in = min(3.1, 0.50 + 0.20 * max(1, n_legend_items))
    leg_w_norm = min(0.34, 2.05 / max(map_w_est, 1.0))
    leg_h_norm = min(0.44, leg_h_in / max(map_h_est, 1.0))

    hy_w_norm = min(0.42, 2.55 / max(map_w_est, 1.0))
    hy_h_norm = min(0.35, 1.85 / max(map_h_est, 1.0))

    ins_w_norm = min(0.24, 1.45 / max(map_w_est, 1.0))
    ins_h_norm = min(0.27, 1.38 / max(map_h_est, 1.0))

    only_legend = (middle_mode is None) and (bottom_mode is None) and allow_legend_in_map
    specs = []
    if middle_mode == "hyeto":
        specs.append(("middle", hy_w_norm, hy_h_norm, "top_right", True))
    elif middle_mode == "rain_inst":
        specs.append(("middle", ins_w_norm, ins_h_norm, "top_right", True))
    if has_legend:
        specs.append(("legend", leg_w_norm, leg_h_norm, "top_right", only_legend))
    if bottom_mode in ("acc", "runoff_step"):
        specs.append(("bottom", ins_w_norm, ins_h_norm, "bottom_right", False))

    inside_map = {}
    leftover = []
    occ = _build_occupancy_grid(in_zone, grid_n=100, pad_cells=3) if in_zone is not None else None
    for name, wn, hn, pref, allow_in_map in specs:
        rect = _find_free_pocket(occ, wn, hn, prefer=pref) if (occ is not None and allow_in_map) else None
        if rect is not None:
            inside_map[name] = rect
        else:
            leftover.append(name)

    if not fixed_canvas:
        sidebar_w = 2.6 if leftover else 0.0
        fig_w = map_w_est + sidebar_w
        fig_h = map_h_est + 0.85
        map_left = 0.02
        map_bot = 0.03
        map_top = 0.895
        map_right = (map_w_est / fig_w) if leftover else 0.98
        strip_mode = "right" if leftover else "none"
    else:
        map_left = p_left
        map_top = p_top
        if not leftover:
            map_bot = p_bot
            map_right = p_right
            strip_mode = "none"
        else:
            pw_fig = p_right - p_left
            ph_fig = p_top - p_bot
            # Choose right sidebar vs bottom strip by whichever gives larger main-map zoom
            right_map_right = p_left + 0.69 * pw_fig
            right_scale = min(
                ((right_map_right - map_left) * fig_w) / map_aspect,
                ph_fig * fig_h,
            )
            bot_strip_h = 0.19 * ph_fig
            bot_map_bot = p_bot + bot_strip_h
            bot_scale = min(
                (pw_fig * fig_w) / map_aspect,
                ((p_top - bot_map_bot) * fig_h),
            )
            if bot_scale > right_scale:
                actual_map_h_fig = min(
                    p_top - bot_map_bot,
                    (pw_fig * fig_w / max(map_aspect, 1e-6)) / max(fig_h, 1e-6),
                )
                extra_v = max(0.0, (p_top - bot_map_bot) - actual_map_h_fig)
                bot_strip_h = min(0.28 * ph_fig, 0.19 * ph_fig + 0.75 * extra_v)
                map_bot = p_bot + bot_strip_h
                map_right = p_right
                strip_mode = "bottom"
            else:
                actual_map_w_fig = min(
                    0.69 * pw_fig,
                    (ph_fig * fig_h * map_aspect) / max(fig_w, 1e-6),
                )
                map_bot = p_bot
                map_right = p_left + max(0.45 * pw_fig, actual_map_w_fig)
                strip_mode = "right"

    map_w_fig = map_right - map_left
    map_h_fig = map_top - map_bot

    placements = {}
    for name, (mx, my, mw, mh) in inside_map.items():
        placements[name] = {
            "in_map": True,
            "rect": [
                map_left + mx * map_w_fig,
                map_bot + my * map_h_fig,
                mw * map_w_fig,
                mh * map_h_fig,
            ],
        }

    if strip_mode == "right":
        sb_x = map_right + 0.008
        sb_w = max(0.06, p_right - sb_x - 0.008)
        y_cursor = p_top - 0.005
        gap = 0.025
        avail_h = (p_top - p_bot) * 0.96
        leg_h = min(0.32, leg_h_in / fig_h) if "legend" in leftover else 0.0
        non_leg = [name for name in leftover if name != "legend"]
        heights = {}
        if "legend" in leftover:
            heights["legend"] = leg_h
        if non_leg:
            rem_h = max(0.10 * len(non_leg), avail_h - leg_h - gap * max(0, len(leftover) - 1))
            weights = {
                name: (1.25 if name == "middle" and middle_mode == "hyeto" else 1.0)
                for name in non_leg
            }
            w_sum = sum(weights.values())
            for name in non_leg:
                heights[name] = min(0.42, rem_h * (weights[name] / max(w_sum, 1e-6)))
        total_h = sum(heights.values()) + gap * max(0, len(leftover) - 1)
        scale_h = min(1.0, avail_h / max(total_h, 0.01))
        for name in leftover:
            hh = heights[name] * scale_h
            y0 = max(p_bot, y_cursor - hh)
            placements[name] = {
                "in_map": False,
                "rect": [sb_x, y0, sb_w, hh],
            }
            y_cursor = y0 - gap
    elif strip_mode == "bottom":
        n_bot = len(leftover)
        pw_fig = p_right - p_left
        ph_fig = p_top - p_bot
        gap_x = 0.012
        total_w = pw_fig - gap_x * max(0, n_bot - 1)
        x_cursor = p_left
        strip_h = max(0.15 * ph_fig, (map_bot - p_bot) - 0.012)
        if leftover == ["legend", "bottom"]:
            slot_widths = [0.56 * total_w, 0.44 * total_w]
        else:
            slot_widths = [total_w / max(1, n_bot)] * n_bot
        for name, sw in zip(leftover, slot_widths):
            placements[name] = {
                "in_map": False,
                "rect": [x_cursor, p_bot + 0.005, sw, strip_h],
            }
            x_cursor += sw + gap_x

    return {
        "fig_w": fig_w,
        "fig_h": fig_h,
        "map_bounds_fig": [map_left, map_right, map_top, map_bot],
        "placements": placements,
    }


def _populate_panel_axes(
    fig, layout_plan, bounds, grid_shape, polygons, style_info, temporal_layers,
    bottom_mode=None, middle_mode=None, inset_shape=None, rain_data=None, t_end_h=None,
    shadow_rgba=None, basemap_rgba=None, hyeto_t_h=None, hyeto_inst_net=None
):
    """Add map axis and widgets for one panel inside fig according to layout_plan."""
    xmin, xmax, ymin, ymax = bounds
    map_left, map_right, map_top, map_bot = layout_plan["map_bounds_fig"]
    placements = layout_plan["placements"]

    ax = fig.add_axes([map_left, map_bot, map_right - map_left, map_top - map_bot])
    ax.set_facecolor("white")
    for spine in ax.spines.values():
        spine.set_visible(False)

    if shadow_rgba is not None:
        ax.imshow(
            shadow_rgba,
            origin="lower",
            extent=[xmin, xmax, ymin, ymax],
            interpolation="bilinear",
            zorder=1,
        )

    if basemap_rgba is not None:
        ax.imshow(
            basemap_rgba,
            origin="lower",
            extent=[xmin, xmax, ymin, ymax],
            interpolation="bilinear",
            zorder=2,
        )

    init_grid = np.full(grid_shape, np.nan, dtype=np.float32)
    if style_info is not None:
        im = ax.imshow(
            init_grid,
            origin="lower",
            extent=[xmin, xmax, ymin, ymax],
            cmap=style_info["cmap"],
            norm=style_info["norm"],
            interpolation="nearest",
            zorder=3,
        )
    else:
        im = ax.imshow(
            init_grid,
            origin="lower",
            extent=[xmin, xmax, ymin, ymax],
            cmap="viridis",
            interpolation="nearest",
            zorder=3,
        )

    for ext, _ in polygons or []:
        ax.plot(ext[:, 0], ext[:, 1], color="#1a1a1a", linewidth=1.3, alpha=0.95, zorder=5)

    palette_pts = ["#e31a1c", "#1f77b4", "#ff7f0e", "#984ea3"]
    scatter_pairs = []
    layer_entries = []
    for l_idx, l_item in enumerate(temporal_layers):
        if l_item["mode"] == "rouge_puis_vert":
            sc_red = ax.scatter(
                [], [], s=56, c="#e31a1c", edgecolors="white", linewidths=0.9, zorder=7
            )
            sc_green = ax.scatter(
                [], [], s=18, c="#33a02c", edgecolors="white", linewidths=0.5, zorder=6
            )
            scatter_pairs.append((sc_red, sc_green))
            dot_red = plt.Line2D(
                [0], [0], marker="o", color="w",
                markerfacecolor="#e31a1c", markeredgecolor="white", markersize=7,
            )
            dot_green = plt.Line2D(
                [0], [0], marker="o", color="w",
                markerfacecolor="#33a02c", markeredgecolor="white", markersize=4.5,
            )
            lbl_nom = (
                "Interventions (pompiers)"
                if l_item["nom"].lower() == "interventions_pompiers"
                else l_item["nom"]
            )
            layer_entries.append(((dot_red, dot_green), lbl_nom))
        else:
            col = palette_pts[l_idx % len(palette_pts)]
            sc = ax.scatter(
                [], [], s=40, c=col, edgecolors="white", linewidths=0.8, zorder=6
            )
            scatter_pairs.append((sc, None))
            dot_other = plt.Line2D(
                [0], [0], marker="o", color="w",
                markerfacecolor=col, markeredgecolor="white", markersize=7,
            )
            layer_entries.append((dot_other, l_item["nom"]))

    ax.set_xlim(xmin, xmax)
    ax.set_ylim(ymin, ymax)
    ax.set_aspect("equal", adjustable="box")
    ax.set_xticks([])
    ax.set_yticks([])

    draw_scale_bar(ax, xmin, xmax, ymin, ymax)

    handles = []
    labels = []
    legend_title = None
    if style_info is not None:
        legend_title = style_info["legend_title"]
        for rgba, lbl in style_info["legend_entries"]:
            handles.append(mpatches.Patch(facecolor=rgba, edgecolor="#555555"))
            labels.append(lbl)
    for h_obj, lbl in layer_entries:
        handles.append(h_obj)
        labels.append(lbl)

    if handles and "legend" in placements:
        lx, ly, lw, lh = placements["legend"]["rect"]
        leg_ncol = 2 if lh < 0.25 else 1
        leg_fs = 6.6 if lh < 0.25 else 7.4
        fig.legend(
            handles=handles,
            labels=labels,
            handler_map={tuple: HandlerTuple(ndivide=None, pad=0.4)},
            title=legend_title,
            loc="upper left",
            bbox_to_anchor=(lx, ly + lh),
            bbox_transform=fig.transFigure,
            ncol=leg_ncol,
            frameon=True,
            facecolor="white",
            framealpha=0.93,
            fontsize=leg_fs,
            title_fontsize=7.8 if lh < 0.25 else 8.4,
        )

    bottom_im = None
    middle_im = None
    hyeto_obj = None

    if bottom_mode in ("acc", "runoff_step") and inset_shape is not None and "bottom" in placements:
        bx, by, bw, bh = placements["bottom"]["rect"]
        cb_w = 0.008
        map_sub_w = max(0.05, bw - cb_w - 0.032)
        mf_style = build_meteo_france_style(bottom_mode)
        bottom_im = _add_runoff_inset(
            fig,
            pos=[bx, by, map_sub_w, bh],
            cax_pos=[bx + map_sub_w + 0.005, by, cb_w, bh],
            bounds=bounds,
            grid_shape=inset_shape,
            polygons=polygons,
            mf_style=mf_style,
        )

    if middle_mode == "hyeto" and "middle" in placements:
        mx, my, mw, mh = placements["middle"]["rect"]
        hyeto_obj = _add_hyeto_inset(
            fig,
            pos=[mx + 0.025, my + 0.020, max(0.06, mw - 0.052), max(0.07, mh - 0.035)],
            rain_data=rain_data,
            t_end_h=t_end_h,
            hyeto_t_h=hyeto_t_h,
            hyeto_inst_net=hyeto_inst_net,
        )
    elif middle_mode == "rain_inst" and inset_shape is not None and "middle" in placements:
        mx, my, mw, mh = placements["middle"]["rect"]
        cb_w = 0.008
        map_sub_w = max(0.05, mw - cb_w - 0.032)
        mf_rain = build_meteo_france_style("rain_inst")
        middle_im = _add_runoff_inset(
            fig,
            pos=[mx, my, map_sub_w, mh],
            cax_pos=[mx + map_sub_w + 0.005, my, cb_w, mh],
            bounds=bounds,
            grid_shape=inset_shape,
            polygons=polygons,
            mf_style=mf_rain,
        )

    return im, scatter_pairs, bottom_im, middle_im, hyeto_obj


def init_template_canvas(
    bounds, grid_shape, polygons, style_info, temporal_layers, titre_evt, dpi,
    bottom_mode=None, middle_mode=None, inset_shape=None, rain_data=None, t_end_h=None,
    shadow_rgba=None, basemap_rgba=None, logo_img=None, in_zone=None,
    target_w_px=None, target_h_px=None, show_header=True,
    hyeto_t_h=None, hyeto_inst_net=None, allow_legend_in_map=True
):
    """Create a persistent single-template matplotlib figure with auto-placed widgets."""
    xmin, xmax, ymin, ymax = bounds
    dx = max(xmax - xmin, 1.0)
    dy = max(ymax - ymin, 1.0)

    n_leg_items = (len(style_info["legend_entries"]) if style_info else 0) + max(1, len(temporal_layers))
    has_legend = bool((style_info and style_info["legend_entries"]) or temporal_layers)
    target_fig_w = (float(target_w_px) / float(dpi)) if target_w_px else None
    target_fig_h = (float(target_h_px) / float(dpi)) if target_h_px else None
    panel_box = None if show_header else (0.015, 0.985, 0.985, 0.015)
    layout_plan = plan_auto_layout(
        in_zone=in_zone,
        map_aspect=dx / dy,
        has_legend=has_legend,
        middle_mode=middle_mode,
        bottom_mode=bottom_mode,
        n_legend_items=n_leg_items,
        target_fig_w=target_fig_w,
        target_fig_h=target_fig_h,
        panel_box=panel_box,
        allow_legend_in_map=allow_legend_in_map,
    )

    fig = plt.figure(figsize=(layout_plan["fig_w"], layout_plan["fig_h"]), dpi=int(dpi))
    fig.patch.set_facecolor("white")

    time_text = None
    if show_header:
        if logo_img is not None:
            ax_logo = fig.add_axes([0.015, 0.912, 0.25, 0.075])
            ax_logo.imshow(logo_img)
            ax_logo.axis("off")

        if titre_evt:
            titre_clean = str(titre_evt).replace("\\n", "\n")
            title_x = 0.54 if logo_img is not None else 0.50
            n_lines = len(titre_clean.splitlines())
            fsize = 10.0 if n_lines >= 3 else (11.2 if n_lines == 2 else 12.5)
            fig.text(title_x, 0.955, titre_clean, fontsize=fsize, fontweight="bold", ha="center", va="center")
        time_text = fig.text(0.985, 0.955, "", ha="right", va="center", fontsize=11.5, fontweight="bold", color="#222222")

    im, scatter_pairs, bottom_im, middle_im, hyeto_obj = _populate_panel_axes(
        fig=fig,
        layout_plan=layout_plan,
        bounds=bounds,
        grid_shape=grid_shape,
        polygons=polygons,
        style_info=style_info,
        temporal_layers=temporal_layers,
        bottom_mode=bottom_mode,
        middle_mode=middle_mode,
        inset_shape=inset_shape,
        rain_data=rain_data,
        t_end_h=t_end_h,
        shadow_rgba=shadow_rgba,
        basemap_rgba=basemap_rgba,
        hyeto_t_h=hyeto_t_h,
        hyeto_inst_net=hyeto_inst_net,
    )
    return fig, im, scatter_pairs, time_text, bottom_im, middle_im, hyeto_obj


def init_banner_canvas(w_px, h_px, titre_evt, logo_img, dpi):
    """Create a standalone top banner figure (logo left, 1-3 line centered title, time right)."""
    fig_w = float(w_px) / float(dpi)
    fig_h = float(h_px) / float(dpi)

    fig = plt.figure(figsize=(fig_w, fig_h), dpi=int(dpi))
    fig.patch.set_facecolor("white")

    if logo_img is not None:
        ax_logo = fig.add_axes([0.008, 0.08, 0.15, 0.84])
        ax_logo.imshow(logo_img)
        ax_logo.axis("off")

    if titre_evt:
        titre_clean = str(titre_evt).replace("\\n", "\n")
        n_lines = len(titre_clean.splitlines())
        fsize = 10.5 if n_lines >= 3 else (12.0 if n_lines == 2 else 14.0)
        fig.text(
            0.50, 0.50, titre_clean,
            fontsize=fsize, fontweight="bold", ha="center", va="center",
            color="#111111", linespacing=1.18,
        )
    time_text = fig.text(
        0.988, 0.50, "", ha="right", va="center", fontsize=12.5, fontweight="bold", color="#222222"
    )
    return fig, time_text


def fig_to_rgba_uint8(fig):
    """Render a matplotlib figure on its Agg canvas and return a uint8 (H, W, 4) RGBA copy."""
    fig.canvas.draw()
    return np.asarray(fig.canvas.buffer_rgba(), dtype=np.uint8).copy()


def _save_rgba_png(rgba, path):
    """Write a uint8 RGBA image cleanly to PNG."""
    try:
        from PIL import Image
        Image.fromarray(rgba, mode="RGBA").save(path)
    except Exception:
        mpimg.imsave(path, rgba)


def _render_chunk_worker(worker_args):
    """Render a contiguous slice [start_idx, end_idx) of frames in a worker process."""
    cfg = worker_args["cfg"]
    cache_path = worker_args["cache_path"]
    start_idx = int(worker_args["start_idx"])
    end_idx = int(worker_args["end_idx"])
    meta = worker_args["meta"]

    res_file = cfg["res_file"]
    out_dir = cfg["out_dir"]
    titre_evt = cfg.get("titre_evt", "")
    dpi = int(cfg.get("dpi", 150))

    polygons = load_valid_zone_polygons(cfg.get("valid_zone_file"))
    temporal_layers = load_temporal_layers(cfg.get("couches_temporelles"), polygons=polygons)
    rain_data = load_spatial_rain_txt(cfg.get("pluie_file"))
    logo_img = (
        mpimg.imread(cfg["logo_file"])
        if cfg.get("logo_file") and os.path.exists(cfg["logo_file"])
        else None
    )

    with np.load(cache_path) as zf:
        valid_mask = zf["valid_mask"]
        in_zone = zf["in_zone"] if meta["has_in_zone"] else None
        valid_tris_sub = zf["valid_tris_sub"]
        valid_sub = zf["valid_sub"]
        ikle = zf["ikle"]
        n0 = zf["n0"]
        n1 = zf["n1"]
        n2 = zf["n2"]
        w0 = zf["w0"]
        w1 = zf["w1"]
        w2 = zf["w2"]
        z_clean = zf["z_clean"] if meta["has_z_clean"] else None
        hole_mask = zf["hole_mask"] if meta["has_hole_mask"] else None
        oh_mask = zf["oh_mask"]
        shadow_rgba = zf["shadow_rgba"] if meta["has_shadow"] else None
        basemap_rgba = zf["basemap_rgba"] if meta["has_basemap"] else None
        rain_cell_idx = zf["rain_cell_idx"] if meta["has_rain_cell"] else None
        hyeto_t_h = zf["hyeto_t_h"]
        hyeto_inst_net = zf["hyeto_inst_net"]
        hyeto_cum_net = zf["hyeto_cum_net"]
        base_oh_map = {
            k: zf[f"base_oh_{k}"]
            for k in meta["base_oh_keys"]
        }

    t0_dt = datetime.fromisoformat(meta["t0_iso"])
    t_end_h = meta["t_end_h"]
    runoff_idx = meta["runoff_idx"]
    free_surf_idx = meta["free_surf_idx"]
    bottom_idx = meta["bottom_idx"]
    needed_vars = meta["needed_vars"]
    grid_shape = tuple(valid_mask.shape)
    inset_shape = tuple(valid_sub.shape)
    bounds = tuple(meta["bounds"])

    stitched_hstack = (
        cfg.get("fusion_mode") == "hstack" and len(cfg["templates"]) == 2
    )
    tpl_specs = {}
    banner_fig = None
    banner_time_text = None
    combined_frames_dir = None

    if stitched_hstack:
        banner_h_px = 90
        final_w_px = int(cfg.get("final_w_px") or 1920)
        final_h_px = int(cfg.get("final_h_px") or 1080)
        panel_w_px = (final_w_px // 2 // 2) * 2
        panel_h_px = ((final_h_px - banner_h_px) // 2) * 2
        banner_fig, banner_time_text = init_banner_canvas(
            w_px=final_w_px,
            h_px=banner_h_px,
            titre_evt=titre_evt,
            logo_img=logo_img,
            dpi=dpi,
        )
        combined_frames_dir = os.path.join(out_dir, "frames_combined")
        os.makedirs(combined_frames_dir, exist_ok=True)
        show_panel_header = False
        allow_legend_in_map = True
    else:
        panel_w_px = cfg.get("target_w_px")
        panel_h_px = cfg.get("target_h_px")
        show_panel_header = True
        allow_legend_in_map = True

    for tpl_idx, (tpl_name, tpl_cfg) in enumerate(cfg["templates"].items()):
        v_idx = meta["tpl_var_idx"][tpl_name]
        qml_path = tpl_cfg.get("qml")
        style_info = parse_qml_colormap(qml_path) if qml_path else None
        frames_dir = os.path.join(out_dir, f"frames_{tpl_name}")
        os.makedirs(frames_dir, exist_ok=True)

        bottom_mode = None
        middle_mode = None
        if runoff_idx is not None:
            if tpl_idx == 0:
                bottom_mode = "acc"
                middle_mode = "hyeto"
            elif tpl_idx == 1:
                bottom_mode = "runoff_step"
                if rain_data is not None:
                    middle_mode = "rain_inst"
        elif rain_data is not None:
            if tpl_idx == 0:
                middle_mode = "hyeto"
            elif tpl_idx == 1:
                middle_mode = "rain_inst"

        fig, im, scatter_pairs, time_text, bottom_im, middle_im, hyeto_obj = init_template_canvas(
            bounds=bounds,
            grid_shape=grid_shape,
            polygons=polygons,
            style_info=style_info,
            temporal_layers=temporal_layers,
            titre_evt=titre_evt,
            dpi=dpi,
            bottom_mode=bottom_mode,
            middle_mode=middle_mode,
            inset_shape=inset_shape,
            rain_data=rain_data,
            t_end_h=t_end_h,
            shadow_rgba=shadow_rgba,
            basemap_rgba=basemap_rgba,
            logo_img=logo_img,
            in_zone=in_zone,
            target_w_px=panel_w_px,
            target_h_px=panel_h_px,
            show_header=show_panel_header,
            hyeto_t_h=hyeto_t_h,
            hyeto_inst_net=hyeto_inst_net,
            allow_legend_in_map=allow_legend_in_map,
        )
        if hyeto_obj is not None and rain_data is None and len(hyeto_inst_net) > 0:
            hyeto_obj["ax_h"].set_ylim(max(1.0, float(np.max(hyeto_inst_net)) * 1.25), 0.0)
            hyeto_obj["ax_c"].set_ylim(0.0, max(5.0, float(np.max(hyeto_cum_net)) * 1.20))
        ds_low = (tpl_cfg.get("dataset") or "").lower()
        is_depth_tpl = (
            "depth" in ds_low or "hauteur" in ds_low or "hwh" in tpl_name.lower()
        )
        tpl_specs[tpl_name] = {
            "var_idx": v_idx,
            "min_visible": style_info["min_visible"] if style_info else -np.inf,
            "apply_etape8": is_depth_tpl and (z_clean is not None) and (hole_mask is not None),
            "apply_oh_fallback": is_depth_tpl and (z_clean is None) and (tpl_name in base_oh_map),
            "base_oh": base_oh_map.get(tpl_name),
            "frames_dir": frames_dir,
            "fig": fig,
            "im": im,
            "scatter_pairs": scatter_pairs,
            "time_text": time_text,
            "bottom_mode": bottom_mode,
            "bottom_im": bottom_im,
            "middle_mode": middle_mode,
            "middle_im": middle_im,
            "hyeto_obj": hyeto_obj,
        }

    with open(res_file, "rb") as fh:
        header = read_serafin_header(fh)
        data_start, frame_bytes, _ = get_serafin_layout(fh, header)

        prev_acc_vals = None
        if runoff_idx is not None and start_idx > 0:
            _, prev_vals = read_serafin_frame_at(
                fh, data_start, frame_bytes, header, start_idx - 1, [runoff_idx]
            )
            if runoff_idx in prev_vals:
                prev_acc_vals = prev_vals[runoff_idx] * 1000.0

        try:
            for frame_idx in range(start_idx, end_idx):
                idx = frame_idx + 1
                t_sec, vals_by_var = read_serafin_frame_at(
                    fh, data_start, frame_bytes, header, frame_idx, needed_vars
                )
                if t_sec is None:
                    break

                current_dt = t0_dt + timedelta(seconds=t_sec)
                dt_str = current_dt.strftime("%d/%m/%Y %H:%M")
                t_hours = float(t_sec) / 3600.0
                pts_by_layer = [
                    split_layer_points(l_item, current_dt)
                    for l_item in temporal_layers
                ]

                acc_sub_grid = None
                step_sub_grid = None
                if runoff_idx is not None:
                    acc_node = vals_by_var[runoff_idx] * 1000.0
                    step_node = (
                        np.zeros_like(acc_node)
                        if prev_acc_vals is None
                        else np.maximum(0.0, acc_node - prev_acc_vals)
                    )
                    prev_acc_vals = acc_node.copy()

                    acc_elem = acc_node[ikle].mean(axis=1)[valid_tris_sub]
                    step_elem = step_node[ikle].mean(axis=1)[valid_tris_sub]

                    acc_sub_grid = np.full(inset_shape, np.nan, dtype=np.float32)
                    acc_sub_grid[valid_sub] = np.where(acc_elem <= 1.0, np.nan, acc_elem)

                    step_sub_grid = np.full(inset_shape, np.nan, dtype=np.float32)
                    step_sub_grid[valid_sub] = np.where(step_elem <= 0.1, np.nan, step_elem)

                rain_sub_grid = None
                if rain_data is not None and rain_cell_idx is not None:
                    r_idx = int(np.searchsorted(rain_data["t_sec"], t_sec, side="left"))
                    r_idx = max(0, min(r_idx, rain_data["n_steps"] - 1))
                    r_vals = rain_data["int_mmh"][r_idx][rain_cell_idx]
                    rain_sub_grid = np.where(valid_sub & (r_vals > 0.1), r_vals, np.nan).astype(np.float32)

                fs_node = vals_by_var.get(free_surf_idx) if free_surf_idx is not None else None
                bot_node = vals_by_var.get(bottom_idx) if bottom_idx is not None else None
                fs_vals = interp_nodal(fs_node, n0, n1, n2, w0, w1, w2) if fs_node is not None else None
                bot_vals = interp_nodal(bot_node, n0, n1, n2, w0, w1, w2) if bot_node is not None else None

                panel_bufs = []
                for tpl_name, spec in tpl_specs.items():
                    node_vals = vals_by_var[spec["var_idx"]]
                    if idx == 1:
                        print(
                            f"[Python] Frame 1 [{tpl_name}] min={node_vals.min():.4f}, max={node_vals.max():.4f}",
                            flush=True,
                        )
                    sampled = interp_nodal(node_vals, n0, n1, n2, w0, w1, w2)

                    if spec["apply_etape8"]:
                        sampled = apply_etape8_antihole(
                            sampled, z_clean, hole_mask, fs_vals=fs_vals, bottom_vals=bot_vals
                        )
                    elif spec["apply_oh_fallback"]:
                        sampled[oh_mask] = np.maximum(0.0, sampled[oh_mask] - spec["base_oh"])

                    sampled = np.where(sampled <= spec["min_visible"], np.nan, sampled)
                    grid = np.full(grid_shape, np.nan, dtype=np.float32)
                    grid[valid_mask] = sampled

                    spec["im"].set_data(grid)
                    for (sc_prim, sc_sec), pts_dict in zip(spec["scatter_pairs"], pts_by_layer):
                        sc_prim.set_offsets(pts_dict["primary"])
                        if sc_sec is not None:
                            sc_sec.set_offsets(pts_dict["secondary"])
                    if spec["time_text"] is not None:
                        spec["time_text"].set_text(dt_str)

                    if spec["bottom_im"] is not None and acc_sub_grid is not None:
                        if spec["bottom_mode"] == "acc":
                            spec["bottom_im"].set_data(acc_sub_grid)
                        else:
                            spec["bottom_im"].set_data(step_sub_grid)

                    if spec["middle_im"] is not None and rain_sub_grid is not None:
                        spec["middle_im"].set_data(rain_sub_grid)

                    if spec["hyeto_obj"] is not None:
                        hy = spec["hyeto_obj"]
                        hy["cursor"].set_xdata([t_hours, t_hours])
                        for b_idx, bar in enumerate(hy["net_bars"]):
                            bar.set_visible(b_idx < idx)
                        if len(hyeto_t_h) > 0:
                            hy["line_cum_net"].set_data(hyeto_t_h[:idx], hyeto_cum_net[:idx])

                    out_panel_png = os.path.join(spec["frames_dir"], f"frame_{idx:05d}.png")
                    if stitched_hstack:
                        rgba_p = fig_to_rgba_uint8(spec["fig"])
                        _save_rgba_png(rgba_p, out_panel_png)
                        panel_bufs.append(rgba_p)
                    else:
                        spec["fig"].savefig(out_panel_png, dpi=dpi)

                if stitched_hstack:
                    banner_time_text.set_text(dt_str)
                    banner_rgba = fig_to_rgba_uint8(banner_fig)
                    body_rgba = np.hstack(panel_bufs)
                    bw = banner_rgba.shape[1]
                    if body_rgba.shape[1] < bw:
                        pad = np.full(
                            (body_rgba.shape[0], bw - body_rgba.shape[1], 4), 255, dtype=np.uint8
                        )
                        body_rgba = np.hstack([body_rgba, pad])
                    elif body_rgba.shape[1] > bw:
                        body_rgba = body_rgba[:, :bw, :]
                    combined_rgba = np.vstack([banner_rgba, body_rgba])
                    out_png = os.path.join(combined_frames_dir, f"frame_{idx:05d}.png")
                    _save_rgba_png(combined_rgba, out_png)

                if idx % 20 == 0 or idx == end_idx:
                    print(f"[Python] Frame {idx} ({dt_str})", flush=True)
        finally:
            if banner_fig is not None:
                plt.close(banner_fig)
            for spec in tpl_specs.values():
                plt.close(spec["fig"])
    return end_idx - start_idx


def main():
    if len(sys.argv) < 2:
        raise SystemExit("Usage: Cartino2D_Etape17_Video_python.py <config_video.json>")

    with open(sys.argv[1], "r", encoding="utf-8") as fh:
        cfg = json.load(fh)

    res_file = cfg["res_file"]
    out_dir = cfg["out_dir"]
    max_frames = cfg.get("max_frames")

    polygons = load_valid_zone_polygons(cfg.get("valid_zone_file"))
    if polygons:
        print(f"[Python] Zone valide chargee ({len(polygons)} polygone(s))", flush=True)

    oh_pts = load_point_coords(cfg.get("ouv_hydrau_file"))
    oh_buf_m = float(cfg.get("ouv_hydrau_buf_m", 15.0))
    if len(oh_pts) > 0:
        print(f"[Python] Ouvrages hydrauliques : {len(oh_pts)} pts (buffer {oh_buf_m} m)", flush=True)

    rain_data = load_spatial_rain_txt(cfg.get("pluie_file"))
    if rain_data is not None:
        print(
            f"[Python] Pluie spatialisee chargee : {rain_data['n_pts']} pts, {rain_data['n_steps']} pas (dt={rain_data['dt_rain_sec']:.0f}s)",
            flush=True,
        )

    with open(res_file, "rb") as fh:
        header = read_serafin_header(fh)
        data_start, frame_bytes, n_frames = get_serafin_layout(fh, header, max_frames=max_frames)
        t_end_sec = read_serafin_end_time(fh, header, max_frames=max_frames)
        t_end_h = max(1.0, t_end_sec / 3600.0)
        print(
            f"[Python] Variables .res : {header['var_names']} ({n_frames} frames, fin={t_end_h:.2f}h)",
            flush=True,
        )

        t0_override = cfg.get("t0_override")
        if t0_override:
            t0_dt = parse_datetime_value(t0_override)
        elif header["t0"] is not None:
            t0_dt = header["t0"]
        else:
            t0_dt = datetime(1970, 1, 1, 0, 0, 0)

        ikle = header["ikle"]
        tri = mtri.Triangulation(header["x"], header["y"], ikle)
        if polygons:
            bounds = compute_zone_bounds(polygons, margin_ratio=0.02)
        else:
            bounds = (
                float(header["x"].min()),
                float(header["x"].max()),
                float(header["y"].min()),
                float(header["y"].max()),
            )

        res_source_path = (
            cfg.get("mnt_final_file") or cfg.get("mnt_nat_file") or cfg.get("bottom_clean_file")
        )
        raw_res_m = get_raster_resolution_m(res_source_path) if res_source_path else None
        target_res_m = max(1.0, raw_res_m) if raw_res_m is not None else None
        tri_idx, valid_mask, in_zone, xx_valid, yy_valid = build_grid_lookup(
            tri, bounds, polygons=polygons, max_dim=1200, res_m=target_res_m
        )
        grid_ny, grid_nx = valid_mask.shape
        dx_m = max(bounds[1] - bounds[0], 1.0)
        if target_res_m is not None:
            print(
                f"[Python] Grille interpolation : {grid_nx}x{grid_ny} px "
                f"(res={dx_m / grid_nx:.2f} m/px, source={os.path.basename(res_source_path)}, MNT={raw_res_m:.2f} m)",
                flush=True,
            )
        else:
            print(
                f"[Python] Grille interpolation : {grid_nx}x{grid_ny} px (defaut max_dim=1200, res={dx_m / grid_nx:.2f} m/px)",
                flush=True,
            )
        valid_tris = tri_idx[valid_mask]
        n0, n1, n2, w0, w1, w2 = compute_barycentric_weights(
            header["x"], header["y"], ikle, valid_tris, xx_valid, yy_valid
        )
        oh_mask = build_oh_mask(xx_valid, yy_valid, oh_pts, oh_buf_m)

        clean_bottom_path = cfg.get("mnt_nat_file") or cfg.get("bottom_clean_file")
        free_surf_idx = try_match_variable_index(
            header["var_names"], ["FREE SURFACE", "SURFACE LIBRE"]
        )
        bottom_idx = try_match_variable_index(
            header["var_names"], ["BOTTOM", "FOND"]
        )
        z_clean = None
        if clean_bottom_path and (free_surf_idx is not None or bottom_idx is not None):
            z_clean = sample_raster_at_points(clean_bottom_path, xx_valid, yy_valid)

        z_for_basemap = z_clean
        if z_for_basemap is None and (cfg.get("mnt_final_file") or clean_bottom_path):
            z_for_basemap = sample_raster_at_points(
                cfg.get("mnt_final_file") or clean_bottom_path, xx_valid, yy_valid
            )
        elif z_for_basemap is None and bottom_idx is not None:
            _, b0_vals = read_serafin_frame_at(
                fh, data_start, frame_bytes, header, 0, [bottom_idx]
            )
            if bottom_idx in b0_vals:
                z_for_basemap = interp_nodal(b0_vals[bottom_idx], n0, n1, n2, w0, w1, w2)

        shadow_rgba = build_outer_shadow_rgba(in_zone) if polygons else None
        basemap_rgba = build_basemap_rgba(
            bounds=bounds,
            in_zone=in_zone,
            valid_mask=valid_mask,
            z_clean=z_clean,
            crs_epsg=int(cfg.get("crs_epsg", 2154)),
            source=cfg.get("basemap_source", "auto"),
            fond_carte_file=cfg.get("fond_carte_file"),
            blur_radius=int(cfg.get("basemap_blur", 2)),
            alpha=float(cfg.get("basemap_alpha", 0.55)),
            hillshade_z_factor=float(cfg.get("hillshade_z_factor", 3.5)),
            z_hillshade=z_for_basemap,
        )

        runoff_idx = None
        if cfg.get("show_runoff_inset", False):
            try:
                runoff_idx = match_variable_index(
                    header["var_names"], cfg.get("runoff_var", "ACC RUNOFF")
                )
                print(
                    f"[Python] Encarts pluie -> variable '{header['var_names'][runoff_idx]}'",
                    flush=True,
                )
            except KeyError as exc:
                print(f"[Python] Avertissement encarts pluie desactives : {exc}", flush=True)

        sub_step = max(1, tri_idx.shape[0] // 220)
        tri_sub = tri_idx[::sub_step, ::sub_step]
        valid_sub = valid_mask[::sub_step, ::sub_step]
        valid_tris_sub = tri_sub[valid_sub]
        inset_shape = tri_sub.shape
        rain_cell_idx = (
            build_rain_cell_lookup(rain_data["coords"], bounds, inset_shape)
            if rain_data is not None
            else None
        )

        tpl_var_idx = {}
        needed_vars = []
        if runoff_idx is not None:
            needed_vars.append(runoff_idx)
        if z_clean is not None or len(oh_pts) > 0:
            if free_surf_idx is not None and free_surf_idx not in needed_vars:
                needed_vars.append(free_surf_idx)
            if bottom_idx is not None and bottom_idx not in needed_vars:
                needed_vars.append(bottom_idx)

        for tpl_name, tpl_cfg in cfg["templates"].items():
            v_idx = match_variable_index(header["var_names"], tpl_cfg.get("dataset"))
            tpl_var_idx[tpl_name] = v_idx
            print(
                f"[Python] Template '{tpl_name}' -> variable '{header['var_names'][v_idx]}'",
                flush=True,
            )
            if v_idx not in needed_vars:
                needed_vars.append(v_idx)

        # Read frame 0 once to precompute z_clean rim healing, hole_mask, and base_oh fallback
        _, f0_vals = read_serafin_frame_at(
            fh, data_start, frame_bytes, header, 0, needed_vars
        )
        bot0 = (
            interp_nodal(f0_vals[bottom_idx], n0, n1, n2, w0, w1, w2)
            if (bottom_idx is not None and bottom_idx in f0_vals)
            else None
        )
        n_healed = 0
        if free_surf_idx is not None or bottom_idx is not None:
            if z_clean is not None or (bot0 is not None and len(oh_pts) > 0):
                z_clean, n_healed = heal_oh_z_clean(
                    z_clean, bot0, xx_valid, yy_valid, oh_pts, oh_buf_m
                )

        hole_mask = None
        if z_clean is not None and (free_surf_idx is not None or bottom_idx is not None):
            hole_mask = oh_mask.copy()
            if bot0 is not None:
                hole_mask |= np.isfinite(z_clean) & ((z_clean - bot0) > 2.0)
            src_lbl = os.path.basename(clean_bottom_path) if clean_bottom_path else "BOTTOM+rim"
            print(
                f"[Python] Anti-trous Etape 8 actif (source={src_lbl}, rebouches_auto={n_healed}) : "
                f"{int(np.sum(hole_mask & np.isfinite(z_clean)))} pixels corriges",
                flush=True,
            )

        base_oh_arrays = {}
        if z_clean is None and np.any(oh_mask):
            for tpl_name, v_idx in tpl_var_idx.items():
                ds_low = (cfg["templates"][tpl_name].get("dataset") or "").lower()
                if "depth" in ds_low or "hauteur" in ds_low or "hwh" in tpl_name.lower():
                    s0 = interp_nodal(f0_vals[v_idx], n0, n1, n2, w0, w1, w2)
                    base_oh_arrays[f"base_oh_{tpl_name}"] = s0[oh_mask].copy()

        # Pre-scan only runoff_idx (fast seek) so hyetograph net series is consistent across workers
        hyeto_t_h = np.empty(0, dtype=np.float64)
        hyeto_inst_net = np.empty(0, dtype=np.float64)
        hyeto_cum_net = np.empty(0, dtype=np.float64)
        if runoff_idx is not None:
            t_list = []
            inst_list = []
            cum_list = []
            prev_acc = None
            prev_t = None
            for k in range(n_frames):
                tk, kv = read_serafin_frame_at(
                    fh, data_start, frame_bytes, header, k, [runoff_idx]
                )
                acc_node = kv[runoff_idx] * 1000.0
                if prev_acc is None or prev_t is None:
                    step_node = np.zeros_like(acc_node)
                    dt_s = 900.0
                else:
                    step_node = np.maximum(0.0, acc_node - prev_acc)
                    dt_s = max(float(tk - prev_t), 1.0)
                prev_acc = acc_node
                prev_t = tk
                acc_elem = acc_node[ikle].mean(axis=1)[valid_tris_sub]
                step_elem = step_node[ikle].mean(axis=1)[valid_tris_sub]
                t_list.append(float(tk) / 3600.0)
                inst_list.append((float(step_elem.mean()) * 3600.0 / dt_s) if len(step_elem) else 0.0)
                cum_list.append(float(acc_elem.mean()) if len(acc_elem) else 0.0)
            hyeto_t_h = np.asarray(t_list, dtype=np.float64)
            hyeto_inst_net = np.asarray(inst_list, dtype=np.float64)
            hyeto_cum_net = np.asarray(cum_list, dtype=np.float64)

    os.makedirs(out_dir, exist_ok=True)
    cache_path = os.path.join(out_dir, "_render_cache.npz")
    np.savez(
        cache_path,
        valid_mask=valid_mask,
        in_zone=in_zone if polygons else np.empty(0, dtype=bool),
        valid_tris_sub=valid_tris_sub,
        valid_sub=valid_sub,
        ikle=ikle,
        n0=n0,
        n1=n1,
        n2=n2,
        w0=w0,
        w1=w1,
        w2=w2,
        z_clean=z_clean if z_clean is not None else np.empty(0),
        hole_mask=hole_mask if hole_mask is not None else np.empty(0, dtype=bool),
        oh_mask=oh_mask,
        shadow_rgba=shadow_rgba if shadow_rgba is not None else np.empty(0),
        basemap_rgba=basemap_rgba if basemap_rgba is not None else np.empty(0),
        rain_cell_idx=rain_cell_idx if rain_cell_idx is not None else np.empty(0, dtype=np.int64),
        hyeto_t_h=hyeto_t_h,
        hyeto_inst_net=hyeto_inst_net,
        hyeto_cum_net=hyeto_cum_net,
        **base_oh_arrays,
    )

    user_workers = cfg.get("n_workers")
    if user_workers is not None:
        workers = max(1, int(user_workers))
    else:
        workers = max(1, min((os.cpu_count() or 2) - 1, 6))
    workers = min(workers, n_frames)

    meta = {
        "bounds": [float(b) for b in bounds],
        "t0_iso": t0_dt.isoformat(),
        "t_end_h": float(t_end_h),
        "runoff_idx": runoff_idx,
        "free_surf_idx": free_surf_idx,
        "bottom_idx": bottom_idx,
        "needed_vars": needed_vars,
        "tpl_var_idx": tpl_var_idx,
        "has_z_clean": z_clean is not None,
        "has_hole_mask": hole_mask is not None,
        "has_in_zone": bool(polygons),
        "has_shadow": shadow_rgba is not None,
        "has_basemap": basemap_rgba is not None,
        "has_rain_cell": rain_cell_idx is not None,
        "base_oh_keys": [k[len("base_oh_"):] for k in base_oh_arrays],
    }

    try:
        if workers <= 1:
            _render_chunk_worker(
                {
                    "cfg": cfg,
                    "cache_path": cache_path,
                    "start_idx": 0,
                    "end_idx": n_frames,
                    "meta": meta,
                }
            )
        else:
            print(f"[Python] Rendu parallele sur {workers} processus ({n_frames} frames)", flush=True)
            edges = np.linspace(0, n_frames, workers + 1, dtype=int)
            tasks = [
                {
                    "cfg": cfg,
                    "cache_path": cache_path,
                    "start_idx": int(edges[i]),
                    "end_idx": int(edges[i + 1]),
                    "meta": meta,
                }
                for i in range(workers)
                if edges[i + 1] > edges[i]
            ]
            with ProcessPoolExecutor(max_workers=workers) as pool:
                list(pool.map(_render_chunk_worker, tasks))
    finally:
        if os.path.exists(cache_path):
            os.remove(cache_path)


if __name__ == "__main__":
    main()
