"""Pure-Python (no-QGIS) headless frame renderer for Cartino2D Etape 17."""

import json
import math
import os
import struct
import sys
import xml.etree.ElementTree as ET
from datetime import datetime, timedelta

import matplotlib
matplotlib.use("Agg")
import matplotlib.colors as mcolors
import matplotlib.patches as mpatches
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


def load_temporal_layers(layers_cfg):
    """Load temporal layers into arrays of (x, y, datetime) records."""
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

        fenetre_min = float(entry.get("fenetre_min", 15))
        loaded.append(
            {
                "nom": entry.get("nom") or os.path.basename(path),
                "xs": np.array(xs, dtype=np.float64),
                "ys": np.array(ys, dtype=np.float64),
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


def build_grid_lookup(tri, bounds, polygons=None, max_dim=1200):
    """Precompute pixel-to-triangle lookup, valid-zone mask, and pixel coords."""
    xmin, xmax, ymin, ymax = bounds
    dx = max(xmax - xmin, 1.0)
    dy = max(ymax - ymin, 1.0)
    if dx >= dy:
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
    return tri_idx, valid_mask, xx[valid_mask], yy[valid_mask]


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
    else:
        bounds = [0.1, 0.5, 1, 2, 4, 7, 12, 20, 35, 60, 100, 150]
        colors = [
            "#C6E2FF", "#7FBFFF", "#3385FF", "#66CC66", "#1A9850", "#99CC00",
            "#FFFF00", "#FFA500", "#FF4500", "#CC0000", "#990099",
        ]
        min_visible = 0.1
        title = "RUNOFF (mm/h)"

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


def init_template_canvas(
    bounds, grid_shape, polygons, style_info, temporal_layers, titre_evt, dpi,
    runoff_inset_mode=None, inset_shape=None
):
    """Create a persistent tight-cropped matplotlib figure for fast per-frame updates."""
    xmin, xmax, ymin, ymax = bounds
    dx = max(xmax - xmin, 1.0)
    dy = max(ymax - ymin, 1.0)
    map_h = 7.6
    map_w = max(4.5, min(11.0, map_h * dx / dy))
    legend_w = 2.6
    fig_w = map_w + legend_w
    fig_h = map_h + 0.8

    fig, ax = plt.subplots(figsize=(fig_w, fig_h), dpi=int(dpi))
    fig.patch.set_facecolor("white")
    ax.set_facecolor("#f3f3f3")

    init_grid = np.full(grid_shape, np.nan, dtype=np.float32)
    if style_info is not None:
        im = ax.imshow(
            init_grid,
            origin="lower",
            extent=[xmin, xmax, ymin, ymax],
            cmap=style_info["cmap"],
            norm=style_info["norm"],
            interpolation="nearest",
            zorder=2,
        )
    else:
        im = ax.imshow(
            init_grid,
            origin="lower",
            extent=[xmin, xmax, ymin, ymax],
            cmap="viridis",
            interpolation="nearest",
            zorder=2,
        )

    for ext, _ in polygons or []:
        ax.plot(ext[:, 0], ext[:, 1], color="#666666", linewidth=0.7, alpha=0.8, zorder=4)

    palette_pts = ["#e31a1c", "#1f77b4", "#ff7f0e", "#984ea3"]
    scatter_pairs = []
    layer_handles = []
    for l_idx, l_item in enumerate(temporal_layers):
        if l_item["mode"] == "rouge_puis_vert":
            sc_red = ax.scatter(
                [], [], s=52, c="#e31a1c", edgecolors="white", linewidths=0.9, zorder=7
            )
            sc_green = ax.scatter(
                [], [], s=34, c="#33a02c", edgecolors="white", linewidths=0.7, zorder=6
            )
            scatter_pairs.append((sc_red, sc_green))
            f_min = int(round(l_item["fenetre_min"]))
            layer_handles.append(
                plt.Line2D(
                    [0], [0], marker="o", color="w",
                    label=f"{l_item['nom']} (< {f_min} min)",
                    markerfacecolor="#e31a1c", markeredgecolor="white", markersize=7,
                )
            )
            layer_handles.append(
                plt.Line2D(
                    [0], [0], marker="o", color="w",
                    label=f"{l_item['nom']} (>= {f_min} min)",
                    markerfacecolor="#33a02c", markeredgecolor="white", markersize=6,
                )
            )
        else:
            col = palette_pts[l_idx % len(palette_pts)]
            sc = ax.scatter(
                [], [], s=40, c=col, edgecolors="white", linewidths=0.8, zorder=6
            )
            scatter_pairs.append((sc, None))
            layer_handles.append(
                plt.Line2D(
                    [0], [0], marker="o", color="w", label=l_item["nom"],
                    markerfacecolor=col, markeredgecolor="white", markersize=7,
                )
            )

    ax.set_xlim(xmin, xmax)
    ax.set_ylim(ymin, ymax)
    ax.set_aspect("equal", adjustable="box")
    ax.set_xticks([])
    ax.set_yticks([])

    if titre_evt:
        fig.suptitle(titre_evt, fontsize=13, fontweight="bold", x=0.03, y=0.97, ha="left")
    time_text = ax.set_title("", loc="right", fontsize=11, fontweight="bold", color="#222222", pad=6)

    draw_scale_bar(ax, xmin, xmax, ymin, ymax)

    handles = []
    legend_title = None
    if style_info is not None:
        legend_title = style_info["legend_title"]
        for rgba, lbl in style_info["legend_entries"]:
            handles.append(mpatches.Patch(facecolor=rgba, edgecolor="#555555", label=lbl))
    handles.extend(layer_handles)

    right_margin = map_w / fig_w
    if handles:
        ax.legend(
            handles=handles,
            title=legend_title,
            loc="upper left",
            bbox_to_anchor=(1.015, 1.0),
            frameon=True,
            facecolor="white",
            framealpha=0.95,
            fontsize=8,
            title_fontsize=9,
        )

    fig.subplots_adjust(left=0.02, right=right_margin, top=0.90, bottom=0.03)

    inset_im = None
    if runoff_inset_mode in ("acc", "inst") and inset_shape is not None:
        mf_style = build_meteo_france_style(runoff_inset_mode)
        br_x = right_margin + 0.015
        br_w = max(0.09, 1.0 - right_margin - 0.105)
        inset_im = _add_runoff_inset(
            fig,
            pos=[br_x, 0.04, br_w, 0.28],
            cax_pos=[br_x + br_w + 0.008, 0.04, 0.012, 0.28],
            bounds=bounds,
            grid_shape=inset_shape,
            polygons=polygons,
            mf_style=mf_style,
        )

    return fig, im, scatter_pairs, time_text, inset_im


def main():
    if len(sys.argv) < 2:
        raise SystemExit("Usage: Cartino2D_Etape17_Video_python.py <config_video.json>")

    with open(sys.argv[1], "r", encoding="utf-8") as fh:
        cfg = json.load(fh)

    res_file = cfg["res_file"]
    out_dir = cfg["out_dir"]
    titre_evt = cfg.get("titre_evt", "")
    dpi = int(cfg.get("dpi", 150))
    max_frames = cfg.get("max_frames")

    polygons = load_valid_zone_polygons(cfg.get("valid_zone_file"))
    if polygons:
        print(f"[Python] Zone valide chargee ({len(polygons)} polygone(s))", flush=True)

    oh_pts = load_point_coords(cfg.get("ouv_hydrau_file"))
    oh_buf_m = float(cfg.get("ouv_hydrau_buf_m", 15.0))
    if len(oh_pts) > 0:
        print(f"[Python] Ouvrages hydrauliques : {len(oh_pts)} pts (buffer {oh_buf_m} m)", flush=True)

    temporal_layers = load_temporal_layers(cfg.get("couches_temporelles"))

    with open(res_file, "rb") as fh:
        header = read_serafin_header(fh)
        print(f"[Python] Variables .res : {header['var_names']}", flush=True)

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

        tri_idx, valid_mask, xx_valid, yy_valid = build_grid_lookup(
            tri, bounds, polygons=polygons, max_dim=1200
        )
        valid_tris = tri_idx[valid_mask]
        oh_mask = build_oh_mask(xx_valid, yy_valid, oh_pts, oh_buf_m)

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

        tpl_specs = {}
        needed_vars = []
        if runoff_idx is not None:
            needed_vars.append(runoff_idx)

        for tpl_idx, (tpl_name, tpl_cfg) in enumerate(cfg["templates"].items()):
            v_idx = match_variable_index(header["var_names"], tpl_cfg.get("dataset"))
            qml_path = tpl_cfg.get("qml")
            style_info = parse_qml_colormap(qml_path) if qml_path else None
            frames_dir = os.path.join(out_dir, f"frames_{tpl_name}")
            os.makedirs(frames_dir, exist_ok=True)
            inset_mode = None
            if runoff_idx is not None:
                if tpl_idx == 0:
                    inset_mode = "acc"
                elif tpl_idx == 1:
                    inset_mode = "inst"
            fig, im, scatter_pairs, time_text, inset_im = init_template_canvas(
                bounds=bounds,
                grid_shape=tri_idx.shape,
                polygons=polygons,
                style_info=style_info,
                temporal_layers=temporal_layers,
                titre_evt=titre_evt,
                dpi=dpi,
                runoff_inset_mode=inset_mode,
                inset_shape=inset_shape,
            )
            ds_low = (tpl_cfg.get("dataset") or "").lower()
            apply_oh = np.any(oh_mask) and (
                "depth" in ds_low or "hauteur" in ds_low or "hwh" in tpl_name.lower()
            )
            print(
                f"[Python] Template '{tpl_name}' -> variable '{header['var_names'][v_idx]}'",
                flush=True,
            )
            tpl_specs[tpl_name] = {
                "var_idx": v_idx,
                "min_visible": style_info["min_visible"] if style_info else -np.inf,
                "apply_oh": apply_oh,
                "base_oh": None,
                "frames_dir": frames_dir,
                "fig": fig,
                "im": im,
                "scatter_pairs": scatter_pairs,
                "time_text": time_text,
                "inset_mode": inset_mode,
                "inset_im": inset_im,
            }
            if v_idx not in needed_vars:
                needed_vars.append(v_idx)

        prev_acc_vals = None
        prev_t_sec = None
        try:
            for idx, (t_sec, vals_by_var) in enumerate(
                iter_serafin_frames(fh, header, needed_vars, max_frames=max_frames),
                start=1,
            ):
                current_dt = t0_dt + timedelta(seconds=t_sec)
                dt_str = current_dt.strftime("%d/%m/%Y %H:%M")
                pts_by_layer = [
                    split_layer_points(l_item, current_dt)
                    for l_item in temporal_layers
                ]

                acc_sub_grid = None
                inst_sub_grid = None
                if runoff_idx is not None:
                    acc_node = vals_by_var[runoff_idx] * 1000.0
                    if prev_acc_vals is None or prev_t_sec is None:
                        inst_node = np.zeros_like(acc_node)
                    else:
                        dt_sec = max(float(t_sec - prev_t_sec), 1.0)
                        inst_node = np.maximum(0.0, acc_node - prev_acc_vals) * (3600.0 / dt_sec)
                    prev_acc_vals = acc_node.copy()
                    prev_t_sec = t_sec

                    acc_elem = acc_node[ikle].mean(axis=1)[valid_tris_sub]
                    inst_elem = inst_node[ikle].mean(axis=1)[valid_tris_sub]

                    acc_sub_grid = np.full(inset_shape, np.nan, dtype=np.float32)
                    acc_sub_grid[valid_sub] = np.where(acc_elem <= 1.0, np.nan, acc_elem)

                    inst_sub_grid = np.full(inset_shape, np.nan, dtype=np.float32)
                    inst_sub_grid[valid_sub] = np.where(inst_elem <= 0.1, np.nan, inst_elem)

                for tpl_name, spec in tpl_specs.items():
                    node_vals = vals_by_var[spec["var_idx"]]
                    if idx == 1:
                        print(
                            f"[Python] Frame 1 [{tpl_name}] min={node_vals.min():.4f}, max={node_vals.max():.4f}",
                            flush=True,
                        )
                    elem_vals = node_vals[ikle].mean(axis=1)
                    grid = np.full(tri_idx.shape, np.nan, dtype=np.float32)
                    sampled = elem_vals[valid_tris]

                    if spec["apply_oh"]:
                        if spec["base_oh"] is None:
                            spec["base_oh"] = sampled[oh_mask].copy()
                        sampled[oh_mask] = np.maximum(0.0, sampled[oh_mask] - spec["base_oh"])

                    sampled = np.where(sampled <= spec["min_visible"], np.nan, sampled)
                    grid[valid_mask] = sampled

                    spec["im"].set_data(grid)
                    for (sc_prim, sc_sec), pts_dict in zip(spec["scatter_pairs"], pts_by_layer):
                        sc_prim.set_offsets(pts_dict["primary"])
                        if sc_sec is not None:
                            sc_sec.set_offsets(pts_dict["secondary"])
                    spec["time_text"].set_text(dt_str)

                    if spec["inset_im"] is not None and acc_sub_grid is not None:
                        if spec["inset_mode"] == "acc":
                            spec["inset_im"].set_data(acc_sub_grid)
                        else:
                            spec["inset_im"].set_data(inst_sub_grid)

                    out_png = os.path.join(spec["frames_dir"], f"frame_{idx:05d}.png")
                    spec["fig"].savefig(out_png, dpi=dpi)

                if idx % 10 == 0 or (max_frames and idx == int(max_frames)):
                    print(f"[Python] Frame {idx} ({dt_str})", flush=True)
        finally:
            for spec in tpl_specs.values():
                plt.close(spec["fig"])


if __name__ == "__main__":
    main()
