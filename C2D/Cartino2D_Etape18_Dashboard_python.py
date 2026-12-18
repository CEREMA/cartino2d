"""Step 18: Interactive Leaflet HTML Dashboard & 8-bit indexed PNG overlay exporter."""

import base64
from concurrent.futures import ProcessPoolExecutor
from datetime import datetime, timedelta, timezone
import html
import io
import json
import math
import os
import re
import sys
import zlib

import numpy as np
from PIL import Image
import matplotlib.tri as mtri

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
if SCRIPT_DIR not in sys.path:
    sys.path.insert(0, SCRIPT_DIR)

from Cartino2D_Etape18_RainObs_python import (
    auto_download_infoclimat_stations,
    auto_download_mf_6min,
    prepare_external_radar,
    prepare_rain_gauges,
)
from Cartino2D_Etape17_Video_python import (
    apply_etape8_antihole,
    build_meteo_france_style,
    build_oh_mask,
    build_zone_mask,
    compute_barycentric_weights,
    compute_zone_bounds,
    filter_points_in_polygons,
    get_raster_resolution_m,
    get_serafin_layout,
    heal_oh_z_clean,
    interp_nodal,
    load_point_coords,
    load_spatial_rain_txt,
    load_valid_zone_polygons,
    match_variable_index,
    parse_datetime_value,
    parse_qml_colormap,
    read_serafin_frame_at,
    read_serafin_header,
    sample_raster_at_points,
    try_match_variable_index,
)


def _dt_to_utc_epoch(dt):
    """Return UTC Unix epoch seconds (integer) for naive/aware datetime."""
    if dt is None:
        return None
    if dt.tzinfo is None:
        return int(round(dt.replace(tzinfo=timezone.utc).timestamp()))
    return int(round(dt.astimezone(timezone.utc).timestamp()))


def transform_xy(xs, ys, src_epsg, dst_epsg):
    """Transform X/Y coordinate arrays between EPSG codes using pyproj or osgeo.osr."""
    xs_arr = np.asarray(xs, dtype=np.float64)
    ys_arr = np.asarray(ys, dtype=np.float64)
    if int(src_epsg) == int(dst_epsg):
        return xs_arr.copy(), ys_arr.copy()

    try:
        from pyproj import Transformer

        tr = Transformer.from_crs(f"EPSG:{int(src_epsg)}", f"EPSG:{int(dst_epsg)}", always_xy=True)
        out_x, out_y = tr.transform(xs_arr, ys_arr)
        return np.asarray(out_x, dtype=np.float64), np.asarray(out_y, dtype=np.float64)
    except ImportError:
        pass

    from osgeo import osr

    sr_src = osr.SpatialReference()
    sr_src.ImportFromEPSG(int(src_epsg))
    sr_src.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    sr_dst = osr.SpatialReference()
    sr_dst.ImportFromEPSG(int(dst_epsg))
    sr_dst.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    ct = osr.CoordinateTransformation(sr_src, sr_dst)

    flat_x = xs_arr.ravel()
    flat_y = ys_arr.ravel()
    pts = ct.TransformPoints(list(zip(flat_x.tolist(), flat_y.tolist())))
    out_x = np.array([p[0] for p in pts], dtype=np.float64).reshape(xs_arr.shape)
    out_y = np.array([p[1] for p in pts], dtype=np.float64).reshape(ys_arr.shape)
    return out_x, out_y


def build_mercator_grid_lookup(
    tri, bounds_src, crs_epsg, polygons=None, res_m=None, max_dim=1600, max_pixels=25000000
):
    """Precompute an EPSG:3857-aligned pixel grid with WGS84 Leaflet bounds."""
    xmin, xmax, ymin, ymax = bounds_src
    # Sample perimeter in source CRS so tilted rectangles map cleanly inside Web Mercator
    bx = np.linspace(xmin, xmax, 9)
    by = np.linspace(ymin, ymax, 9)
    edge_x = np.concatenate([bx, np.full(9, xmax), bx[::-1], np.full(9, xmin)])
    edge_y = np.concatenate([np.full(9, ymin), by, np.full(9, ymax), by[::-1]])
    mx_edge, my_edge = transform_xy(edge_x, edge_y, crs_epsg, 3857)
    mx_min, mx_max = float(np.min(mx_edge)), float(np.max(mx_edge))
    my_min, my_max = float(np.min(my_edge)), float(np.max(my_edge))

    lons_c, lats_c = transform_xy([mx_min, mx_max], [my_min, my_max], 3857, 4326)
    lat_s, lat_n = float(lats_c[0]), float(lats_c[1])
    lon_w, lon_e = float(lons_c[0]), float(lons_c[1])
    bounds_wgs84 = [[lat_s, lon_w], [lat_n, lon_e]]

    lat_mid = 0.5 * (lat_s + lat_n)
    merc_scale = 1.0 / max(math.cos(math.radians(lat_mid)), 0.1)
    dx_ground = max((mx_max - mx_min) / merc_scale, 1.0)
    dy_ground = max((my_max - my_min) / merc_scale, 1.0)

    if res_m is not None and float(res_m) > 0.0:
        eff_res = max(1.0, float(res_m))
        nx = max(200, int(round(dx_ground / eff_res)))
        ny = max(200, int(round(dy_ground / eff_res)))
        if nx * ny > int(max_pixels):
            sc = math.sqrt(float(max_pixels) / float(nx * ny))
            nx = max(200, int(round(nx * sc)))
            ny = max(200, int(round(ny * sc)))
            print(
                f"[Python] Avertissement resolution dashboard cappee a {nx}x{ny} px ({dx_ground / nx:.2f} m/px)",
                flush=True,
            )
    elif dx_ground >= dy_ground:
        nx = int(max_dim)
        ny = max(200, int(round(max_dim * dy_ground / dx_ground)))
    else:
        ny = int(max_dim)
        nx = max(200, int(round(max_dim * dx_ground / dy_ground)))

    # Coarse 64x64 EPSG:3857 -> src_crs reprojection + fast vectorized bilinear upsample
    c_n = 64
    c_mx = np.linspace(mx_min, mx_max, c_n)
    c_my = np.linspace(my_min, my_max, c_n)
    cmxx, cmyy = np.meshgrid(c_mx, c_my)
    cs_x, cs_y = transform_xy(cmxx, cmyy, 3857, crs_epsg)

    fy = np.linspace(0.0, float(c_n - 1), ny)
    fx = np.linspace(0.0, float(c_n - 1), nx)
    iy0 = np.clip(np.floor(fy).astype(np.int32), 0, c_n - 2)
    ix0 = np.clip(np.floor(fx).astype(np.int32), 0, c_n - 2)
    wy = (fy - iy0)[:, None]
    wx = (fx - ix0)[None, :]

    x_src = (
        (1.0 - wy) * (1.0 - wx) * cs_x[np.ix_(iy0, ix0)]
        + (1.0 - wy) * wx * cs_x[np.ix_(iy0, ix0 + 1)]
        + wy * (1.0 - wx) * cs_x[np.ix_(iy0 + 1, ix0)]
        + wy * wx * cs_x[np.ix_(iy0 + 1, ix0 + 1)]
    )
    y_src = (
        (1.0 - wy) * (1.0 - wx) * cs_y[np.ix_(iy0, ix0)]
        + (1.0 - wy) * wx * cs_y[np.ix_(iy0, ix0 + 1)]
        + wy * (1.0 - wx) * cs_y[np.ix_(iy0 + 1, ix0)]
        + wy * wx * cs_y[np.ix_(iy0 + 1, ix0 + 1)]
    )

    tri_idx = tri.get_trifinder()(x_src, y_src)
    in_zone = build_zone_mask(polygons, x_src, y_src)
    valid_mask = (tri_idx >= 0) & in_zone
    return (
        tri_idx, valid_mask, in_zone, x_src[valid_mask], y_src[valid_mask],
        bounds_wgs84, dx_ground, x_src, y_src
    )


def apply_etape8_antihole_hsf(hsf_vals, depth_vals, z_clean, hole_mask, fs_vals=None, bottom_vals=None):
    """Attenuate or zero culvert flowrate (HSF) on OH pixels proportionally to cleaned Etape 8 water depth."""
    if z_clean is None or hole_mask is None or not np.any(hole_mask):
        return hsf_vals
    d_ref = depth_vals
    if d_ref is None and fs_vals is not None and bottom_vals is not None:
        d_ref = np.maximum(0.0, fs_vals - bottom_vals)
    if d_ref is None:
        return hsf_vals
    h_clean = apply_etape8_antihole(d_ref, z_clean, hole_mask, fs_vals=fs_vals, bottom_vals=bottom_vals)
    out = hsf_vals.copy()
    m = hole_mask & np.isfinite(d_ref) & np.isfinite(h_clean)
    ratio = np.where(d_ref[m] > 1e-6, np.clip(h_clean[m] / np.maximum(d_ref[m], 1e-6), 0.0, 1.0), 0.0)
    out[m] = out[m] * ratio
    return out


def build_mf_palette(mode):
    """Build 256-entry RGB palette and legend for Meteo-France runoff/rainfall layers."""
    mf = build_meteo_france_style(mode)
    bounds = np.asarray(mf["bounds"], dtype=np.float64)
    finite_colors = list(mf["cmap"].colors)
    over_color = mf["cmap"].get_over()

    def _to_rgb_bytes(c):
        import matplotlib.colors as mcolors
        rgba = mcolors.to_rgba(c)
        return [int(round(max(0.0, min(1.0, v)) * 255)) for v in rgba[:3]]

    palette = [0, 0, 0] * 256
    for idx, col in enumerate(finite_colors, start=1):
        if idx >= 255:
            break
        palette[idx * 3 : idx * 3 + 3] = _to_rgb_bytes(col)
    over_idx = min(255, len(finite_colors) + 1)
    palette[over_idx * 3 : over_idx * 3 + 3] = _to_rgb_bytes(over_color)

    legend_items = []
    for i in range(len(finite_colors)):
        rgb = _to_rgb_bytes(finite_colors[i])
        legend_items.append({
            "color": f"#{rgb[0]:02x}{rgb[1]:02x}{rgb[2]:02x}",
            "label": f"{bounds[i]:g} - {bounds[i + 1]:g}",
        })
    over_rgb = _to_rgb_bytes(over_color)
    legend_items.append({
        "color": f"#{over_rgb[0]:02x}{over_rgb[1]:02x}{over_rgb[2]:02x}",
        "label": f"> {bounds[-1]:g}",
    })

    return {
        "boundaries": bounds,
        "min_visible": float(mf["min_visible"]),
        "palette_768": palette,
        "legend_title": mf["title"],
        "legend": legend_items,
    }


def build_webgl_mesh_geometry(x_nodes, y_nodes, ikle, crs_epsg, polygons=None):
    """Clip mesh triangles to polygons, normalize to EPSG:3857 [0..1], and pack zlib+b64 buffers."""
    if polygons:
        cx = np.mean(x_nodes[ikle], axis=1)
        cy = np.mean(y_nodes[ikle], axis=1)
        keep_tris = build_zone_mask(polygons, cx, cy)
        active_tris = ikle[keep_tris] if np.any(keep_tris) else ikle
    else:
        active_tris = ikle

    orig_node_idx, inv_idx = np.unique(active_tris.ravel(), return_inverse=True)
    compact_ikle = inv_idx.reshape(-1, 3).astype(np.uint32)
    node_x = np.asarray(x_nodes[orig_node_idx], dtype=np.float64)
    node_y = np.asarray(y_nodes[orig_node_idx], dtype=np.float64)

    mx, my = transform_xy(node_x, node_y, crs_epsg, 3857)
    mx_min, mx_max = float(np.min(mx)), float(np.max(mx))
    my_min, my_max = float(np.min(my)), float(np.max(my))
    mx_span = max(mx_max - mx_min, 1.0)
    my_span = max(my_max - my_min, 1.0)

    lons_c, lats_c = transform_xy([mx_min, mx_max], [my_min, my_max], 3857, 4326)
    bounds_wgs84 = [
        [float(lats_c[0]), float(lons_c[0])],
        [float(lats_c[1]), float(lons_c[1])],
    ]

    u = ((mx - mx_min) / mx_span).astype(np.float32)
    v = ((my - my_min) / my_span).astype(np.float32)
    pos_bytes = np.column_stack([u, v]).astype(np.float32).tobytes()
    idx_bytes = compact_ikle.astype(np.uint32).tobytes()

    return {
        "orig_node_idx": orig_node_idx,
        "node_x": node_x,
        "node_y": node_y,
        "n_nodes": int(len(orig_node_idx)),
        "n_tris": int(len(compact_ikle)),
        "merc_bounds": [mx_min, my_min, mx_max, my_max],
        "bounds_wgs84": bounds_wgs84,
        "pos_b64": base64.b64encode(zlib.compress(pos_bytes, level=6)).decode("ascii"),
        "idx_b64": base64.b64encode(zlib.compress(idx_bytes, level=6)).decode("ascii"),
    }


def build_webgl_palette_rgba256(style_info):
    """Build 256-entry RGBA palette and quantization metadata matching QML discrete bins."""
    boundaries = np.asarray(style_info["norm"].boundaries, dtype=np.float64)
    finite_colors = list(style_info["cmap"].colors)
    over_color = tuple(style_info["cmap"].get_over())
    n_finite = len(finite_colors)
    n_bins = max(1, n_finite + 1)
    buckets = max(1, 248 // n_bins)

    rgba_flat = [0, 0, 0, 0] * 256
    for j, rgba in enumerate(finite_colors):
        rgb = [int(round(max(0.0, min(1.0, c)) * 255)) for c in rgba[:3]]
        start_i = 1 + j * buckets
        end_i = min(256, start_i + buckets)
        for idx in range(start_i, end_i):
            rgba_flat[idx * 4 : idx * 4 + 4] = [rgb[0], rgb[1], rgb[2], 255]

    over_rgb = [int(round(max(0.0, min(1.0, c)) * 255)) for c in over_color[:3]]
    over_start = min(255, 1 + n_finite * buckets)
    for idx in range(over_start, 256):
        rgba_flat[idx * 4 : idx * 4 + 4] = [over_rgb[0], over_rgb[1], over_rgb[2], 255]

    legend_items = []
    for rgba, lbl in style_info["legend_entries"]:
        r, g, b = [int(round(max(0.0, min(1.0, c)) * 255)) for c in rgba[:3]]
        legend_items.append({"color": f"#{r:02x}{g:02x}{b:02x}", "label": str(lbl)})

    return {
        "boundaries": boundaries,
        "min_visible": float(style_info["min_visible"]),
        "n_finite": n_finite,
        "buckets": buckets,
        "palette_rgba256": rgba_flat,
        "legend_title": style_info["legend_title"],
        "legend": legend_items,
    }


def quantize_nodal_to_uint8(vals_1d, boundaries, min_visible, n_finite, buckets):
    """Piecewise-linear quantization of nodal values to uint8 (0 = transparent)."""
    vals = np.asarray(vals_1d, dtype=np.float64)
    out = np.zeros(vals.shape[0], dtype=np.uint8)
    vis = np.isfinite(vals) & (vals > float(min_visible))
    if not np.any(vis):
        return out

    for j in range(n_finite):
        lo = float(boundaries[j])
        hi = float(boundaries[j + 1])
        m = vis & (vals >= lo) & (vals < hi)
        if np.any(m):
            frac = (vals[m] - lo) / max(hi - lo, 1e-12)
            q = 1 + j * buckets + np.clip(np.floor(frac * buckets), 0, buckets - 1)
            out[m] = np.clip(q, 1, 255).astype(np.uint8)

    m_over = vis & (vals >= float(boundaries[-1]))
    if np.any(m_over):
        out[m_over] = min(255, 1 + n_finite * buckets)
    return out


def build_qml_palette(style_info):
    """Build 256-entry RGB palette (0 = transparent, 1..K = QML classes) and bin edges."""
    boundaries = np.asarray(style_info["norm"].boundaries, dtype=np.float64)
    finite_colors = list(style_info["cmap"].colors)
    over_color = tuple(style_info["cmap"].get_over())

    palette = [0, 0, 0] * 256
    for idx, rgba in enumerate(finite_colors, start=1):
        if idx >= 255:
            break
        palette[idx * 3 : idx * 3 + 3] = [
            int(round(max(0.0, min(1.0, c)) * 255)) for c in rgba[:3]
        ]

    over_idx = min(255, len(finite_colors) + 1)
    palette[over_idx * 3 : over_idx * 3 + 3] = [
        int(round(max(0.0, min(1.0, c)) * 255)) for c in over_color[:3]
    ]

    legend_items = []
    for rgba, lbl in style_info["legend_entries"]:
        r, g, b = [int(round(max(0.0, min(1.0, c)) * 255)) for c in rgba[:3]]
        legend_items.append({"color": f"#{r:02x}{g:02x}{b:02x}", "label": str(lbl)})

    return {
        "boundaries": boundaries,
        "min_visible": float(style_info["min_visible"]),
        "palette_768": palette,
        "legend_title": style_info["legend_title"],
        "legend": legend_items,
    }


def classify_to_uint8(sampled_1d, valid_mask, grid_shape, boundaries, min_visible):
    """Map interpolated physical values to uint8 class indices (0 = transparent)."""
    cls_valid = np.zeros(sampled_1d.shape[0], dtype=np.uint8)
    vis = np.isfinite(sampled_1d) & (sampled_1d > float(min_visible))
    if np.any(vis):
        edges = boundaries[1:]
        cls_vals = np.digitize(sampled_1d[vis], edges, right=False) + 1
        cls_valid[vis] = np.clip(cls_vals, 1, 255).astype(np.uint8)

    grid = np.zeros(grid_shape, dtype=np.uint8)
    grid[valid_mask] = cls_valid
    return grid


def save_indexed_png(cls_grid_u8, palette_768, path):
    """Save a north-up 8-bit paletted PNG with palette index 0 transparent."""
    img = Image.fromarray(np.flipud(cls_grid_u8), mode="P")
    img.putpalette(palette_768)
    img.save(path, format="PNG", transparency=0, optimize=True)


def _clean_attr_value(val):
    if val is None:
        return None
    s = str(val).strip()
    if not s or s.upper() in ("NULL", "NONE", "NAN", "NAT"):
        return None
    return s


def _read_vector_points_rich(path, col_date, col_heure):
    """Read point coords, date/time strings, and up to 12 attribute pairs per feature."""
    try:
        import geopandas as gpd

        gdf = gpd.read_file(path)
        attr_cols = [c for c in gdf.columns if c != gdf.geometry.name][:12]
        records = []
        for _, row in gdf.iterrows():
            geom = row.geometry
            if geom is None or geom.is_empty:
                continue
            pt = geom if geom.geom_type == "Point" else geom.representative_point()
            attrs = {}
            for col in attr_cols:
                cv = _clean_attr_value(row[col])
                if cv is not None:
                    attrs[str(col)] = cv
            records.append(
                (float(pt.x), float(pt.y), row[col_date], row[col_heure] if col_heure else None, attrs)
            )
        return records
    except ImportError:
        pass

    try:
        import shapefile

        sf = shapefile.Reader(path)
        fields = [f[0] for f in sf.fields[1:]]
        idx_d = fields.index(col_date)
        idx_h = fields.index(col_heure) if col_heure else None
        keep_cols = fields[:12]
        records = []
        for sr in sf.iterShapeRecords():
            pts = sr.shape.points
            if not pts:
                continue
            attrs = {}
            for f_idx, col in enumerate(keep_cols):
                cv = _clean_attr_value(sr.record[f_idx])
                if cv is not None:
                    attrs[str(col)] = cv
            records.append(
                (
                    float(pts[0][0]),
                    float(pts[0][1]),
                    sr.record[idx_d],
                    sr.record[idx_h] if idx_h is not None else None,
                    attrs,
                )
            )
        return records
    except ImportError:
        pass

    from osgeo import ogr

    ds = ogr.Open(path)
    if ds is None:
        raise RuntimeError(f"Impossible d'ouvrir la couche : {path}")
    lyr = ds.GetLayer(0)
    defn = lyr.GetLayerDefn()
    field_names = [defn.GetFieldDefn(i).GetName() for i in range(defn.GetFieldCount())][:12]
    records = []
    for feat in lyr:
        geom = feat.GetGeometryRef()
        if geom is None:
            continue
        pt = geom.Centroid()
        attrs = {}
        for col in field_names:
            cv = _clean_attr_value(feat.GetField(col))
            if cv is not None:
                attrs[str(col)] = cv
        records.append(
            (
                float(pt.GetX()),
                float(pt.GetY()),
                feat.GetField(col_date),
                feat.GetField(col_heure) if col_heure else None,
                attrs,
            )
        )
    return records


def load_temporal_layers_rich(layers_cfg, polygons, crs_epsg, t0_dt):
    """Load temporal vector points clipped to polygons and converted to WGS84 for Leaflet."""
    out_layers = []
    for entry in layers_cfg or []:
        path = entry["path"]
        raw_records = _read_vector_points_rich(path, entry["col_date"], entry.get("col_heure"))
        fmt = entry.get("format_dt")
        xs, ys, dts, attrs_list = [], [], [], []
        for x_pt, y_pt, d_val, h_val, attrs in raw_records:
            dt = parse_datetime_value(d_val, h_val, fmt)
            if dt is not None:
                xs.append(x_pt)
                ys.append(y_pt)
                dts.append(dt)
                attrs_list.append(attrs)

        xs_arr = np.array(xs, dtype=np.float64)
        ys_arr = np.array(ys, dtype=np.float64)
        if polygons and len(xs_arr) > 0:
            mask = build_zone_mask(polygons, xs_arr, ys_arr)
            xs_arr = xs_arr[mask]
            ys_arr = ys_arr[mask]
            dts = [dt for dt, m in zip(dts, mask) if m]
            attrs_list = [a for a, m in zip(attrs_list, mask) if m]

        if len(xs_arr) > 0:
            lons, lats = transform_xy(xs_arr, ys_arr, crs_epsg, 4326)
        else:
            lons, lats = np.empty(0), np.empty(0)

        fenetre_min = float(entry.get("fenetre_min", 30))
        pts_json = []
        for idx_p in range(len(dts)):
            dt = dts[idx_p]
            t_sec_rel = (dt - t0_dt).total_seconds()
            pts_json.append(
                {
                    "lat": round(float(lats[idx_p]), 6),
                    "lon": round(float(lons[idx_p]), 6),
                    "t_sec": round(float(t_sec_rel), 1),
                    "t_utc_sec": _dt_to_utc_epoch(dt),
                    "dt_str": dt.strftime("%d/%m/%Y %H:%M"),
                    "attrs": attrs_list[idx_p],
                }
            )
        pts_json.sort(key=lambda item: item["t_sec"])

        raw_nom = entry.get("nom") or os.path.basename(path)
        lbl_nom = (
            "Interventions (pompiers)"
            if str(raw_nom).lower() == "interventions_pompiers"
            else str(raw_nom)
        )
        out_layers.append(
            {
                "nom": lbl_nom,
                "mode": entry.get("mode", "rouge_puis_vert"),
                "fenetre_min": fenetre_min,
                "fenetre_sec": fenetre_min * 60.0,
                "points": pts_json,
            }
        )
    return out_layers


def _polygons_to_wgs84_coords(polygons, crs_epsg):
    """Convert exterior boundary rings to nested [lat, lon] lists for Leaflet L.polyline."""
    rings = []
    for ext, _ in polygons or []:
        if len(ext) < 3:
            continue
        lons, lats = transform_xy(ext[:, 0], ext[:, 1], crs_epsg, 4326)
        rings.append([[round(float(la), 6), round(float(lo), 6)] for la, lo in zip(lats, lons)])
    return rings


def _export_chunk_worker(worker_args):
    """Export indexed 8-bit PNG overlays for a contiguous range [start_idx, end_idx)."""
    cfg = worker_args["cfg"]
    cache_path = worker_args["cache_path"]
    start_idx = int(worker_args["start_idx"])
    end_idx = int(worker_args["end_idx"])
    meta = worker_args["meta"]

    res_file = cfg["res_file"]
    out_dir = cfg["out_dir"]
    rain_data = load_spatial_rain_txt(cfg.get("pluie_file")) if meta["has_rain_data"] else None
    with np.load(cache_path) as zf:
        valid_mask = zf["valid_mask"]
        n0 = zf["n0"]
        n1 = zf["n1"]
        n2 = zf["n2"]
        w0 = zf["w0"]
        w1 = zf["w1"]
        w2 = zf["w2"]
        z_clean = zf["z_clean"] if meta["has_z_clean"] else None
        hole_mask = zf["hole_mask"] if meta["has_hole_mask"] else None
        oh_mask = zf["oh_mask"]
        base_oh_map = {k: zf[f"base_oh_{k}"] for k in meta["base_oh_keys"]}
        ikle = zf["ikle"] if meta["has_subgrid"] else None
        valid_sub = zf["valid_sub"] if meta["has_subgrid"] else None
        valid_tris_sub = zf["valid_tris_sub"] if meta["has_subgrid"] else None
        rain_cell_idx = zf["rain_cell_idx"] if meta["has_rain_cell"] else None

    grid_shape = tuple(valid_mask.shape)
    inset_shape = tuple(valid_sub.shape) if valid_sub is not None else None
    free_surf_idx = meta["free_surf_idx"]
    bottom_idx = meta["bottom_idx"]
    depth_idx = meta["depth_idx"]
    runoff_idx = meta["runoff_idx"]
    needed_vars = meta["needed_vars"]

    tpl_specs = {}
    for tpl_name, tpl_cfg in cfg["templates"].items():
        qml_path = tpl_cfg.get("qml")
        style_info = parse_qml_colormap(qml_path) if qml_path else None
        pal_info = build_qml_palette(style_info)
        ov_dir = os.path.join(out_dir, "overlays", tpl_name)
        os.makedirs(ov_dir, exist_ok=True)
        ds_low = (tpl_cfg.get("dataset") or "").lower()
        is_depth_tpl = "depth" in ds_low or "hauteur" in ds_low or "hwh" in tpl_name.lower()
        is_flow_tpl = "flowrate" in ds_low or "debit" in ds_low or "hsf" in tpl_name.lower()
        tpl_specs[tpl_name] = {
            "var_idx": meta["tpl_var_idx"][tpl_name],
            "boundaries": pal_info["boundaries"],
            "min_visible": pal_info["min_visible"],
            "palette_768": pal_info["palette_768"],
            "is_depth": is_depth_tpl,
            "is_flow": is_flow_tpl,
            "apply_etape8": (is_depth_tpl or is_flow_tpl) and (z_clean is not None) and (hole_mask is not None),
            "apply_oh_fallback": (is_depth_tpl or is_flow_tpl) and (z_clean is None) and (tpl_name in base_oh_map),
            "base_oh": base_oh_map.get(tpl_name),
            "ov_dir": ov_dir,
        }

    rain_specs = {}
    if runoff_idx is not None and valid_sub is not None:
        for rkey, rmode in (("ACC_RUNOFF", "acc"), ("RUNOFF", "runoff_step")):
            rpal = build_mf_palette(rmode)
            rdir = os.path.join(out_dir, "overlays", rkey)
            os.makedirs(rdir, exist_ok=True)
            rain_specs[rkey] = {**rpal, "ov_dir": rdir}
    if rain_data is not None and rain_cell_idx is not None and valid_sub is not None:
        rpal = build_mf_palette("rain_inst")
        rdir = os.path.join(out_dir, "overlays", "PLUIE_BRUTE")
        os.makedirs(rdir, exist_ok=True)
        rain_specs["PLUIE_BRUTE"] = {**rpal, "ov_dir": rdir}

    t0_dt = datetime.fromisoformat(meta["t0_iso"])
    frames_meta = []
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

        for frame_idx in range(start_idx, end_idx):
            idx = frame_idx + 1
            t_sec, vals_by_var = read_serafin_frame_at(
                fh, data_start, frame_bytes, header, frame_idx, needed_vars
            )
            if t_sec is None:
                break

            dt_cur = t0_dt + timedelta(seconds=float(t_sec))
            dt_str = dt_cur.strftime("%d/%m/%Y %H:%M")
            frames_meta.append(
                {
                    "idx": idx,
                    "t_sec": round(float(t_sec), 1),
                    "t_h": round(float(t_sec) / 3600.0, 4),
                    "t_utc_sec": _dt_to_utc_epoch(dt_cur),
                    "dt_str": dt_str,
                }
            )

            fs_node = vals_by_var.get(free_surf_idx) if free_surf_idx is not None else None
            bot_node = vals_by_var.get(bottom_idx) if bottom_idx is not None else None
            d_node = vals_by_var.get(depth_idx) if depth_idx is not None else None
            fs_vals = interp_nodal(fs_node, n0, n1, n2, w0, w1, w2) if fs_node is not None else None
            bot_vals = interp_nodal(bot_node, n0, n1, n2, w0, w1, w2) if bot_node is not None else None
            depth_vals = interp_nodal(d_node, n0, n1, n2, w0, w1, w2) if d_node is not None else None

            for tpl_name, spec in tpl_specs.items():
                sampled = interp_nodal(vals_by_var[spec["var_idx"]], n0, n1, n2, w0, w1, w2)
                if spec["apply_etape8"]:
                    if spec["is_depth"]:
                        sampled = apply_etape8_antihole(
                            sampled, z_clean, hole_mask, fs_vals=fs_vals, bottom_vals=bot_vals
                        )
                    elif spec["is_flow"]:
                        sampled = apply_etape8_antihole_hsf(
                            sampled, depth_vals, z_clean, hole_mask, fs_vals=fs_vals, bottom_vals=bot_vals
                        )
                elif spec["apply_oh_fallback"]:
                    sampled[oh_mask] = np.maximum(0.0, sampled[oh_mask] - spec["base_oh"])

                cls_u8 = classify_to_uint8(
                    sampled, valid_mask, grid_shape, spec["boundaries"], spec["min_visible"]
                )
                out_png = os.path.join(spec["ov_dir"], f"frame_{idx:05d}.png")
                save_indexed_png(cls_u8, spec["palette_768"], out_png)

            if "ACC_RUNOFF" in rain_specs and runoff_idx is not None:
                acc_node = vals_by_var[runoff_idx] * 1000.0
                step_node = (
                    np.zeros_like(acc_node)
                    if prev_acc_vals is None
                    else np.maximum(0.0, acc_node - prev_acc_vals)
                )
                prev_acc_vals = acc_node.copy()

                acc_elem = acc_node[ikle].mean(axis=1)[valid_tris_sub]
                step_elem = step_node[ikle].mean(axis=1)[valid_tris_sub]

                sp_acc = rain_specs["ACC_RUNOFF"]
                u8_acc = classify_to_uint8(
                    acc_elem, valid_sub, inset_shape, sp_acc["boundaries"], sp_acc["min_visible"]
                )
                save_indexed_png(
                    u8_acc, sp_acc["palette_768"], os.path.join(sp_acc["ov_dir"], f"frame_{idx:05d}.png")
                )

                sp_step = rain_specs["RUNOFF"]
                u8_step = classify_to_uint8(
                    step_elem, valid_sub, inset_shape, sp_step["boundaries"], sp_step["min_visible"]
                )
                save_indexed_png(
                    u8_step, sp_step["palette_768"], os.path.join(sp_step["ov_dir"], f"frame_{idx:05d}.png")
                )

            if "PLUIE_BRUTE" in rain_specs and rain_data is not None:
                r_idx = int(np.searchsorted(rain_data["t_sec"], t_sec, side="left"))
                r_idx = max(0, min(r_idx, rain_data["n_steps"] - 1))
                r_valid = rain_data["int_mmh"][r_idx][rain_cell_idx][valid_sub]
                sp_pl = rain_specs["PLUIE_BRUTE"]
                u8_pl = classify_to_uint8(
                    r_valid, valid_sub, inset_shape, sp_pl["boundaries"], sp_pl["min_visible"]
                )
                save_indexed_png(
                    u8_pl, sp_pl["palette_768"], os.path.join(sp_pl["ov_dir"], f"frame_{idx:05d}.png")
                )

            if idx % 20 == 0 or idx == end_idx:
                print(f"[Python] Overlay {idx} ({dt_str})", flush=True)

    return frames_meta


def _export_webgl_chunk_worker(worker_args):
    """Export zlib+b64 quantized nodal frames (+ optional rain PNGs) for a chunk."""
    cfg = worker_args["cfg"]
    cache_path = worker_args["cache_path"]
    start_idx = int(worker_args["start_idx"])
    end_idx = int(worker_args["end_idx"])
    meta = worker_args["meta"]

    res_file = cfg["res_file"]
    out_dir = cfg["out_dir"]
    rain_data = load_spatial_rain_txt(cfg.get("pluie_file")) if meta["has_rain_data"] else None

    with np.load(cache_path) as zf:
        orig_node_idx = zf["orig_node_idx"]
        z_clean = zf["z_clean"] if meta["has_z_clean"] else None
        hole_mask = zf["hole_mask"] if meta["has_hole_mask"] else None
        oh_mask = zf["oh_mask"]
        base_oh_map = {k: zf[f"base_oh_{k}"] for k in meta["base_oh_keys"]}
        ikle = zf["ikle"] if meta["has_subgrid"] else None
        valid_sub = zf["valid_sub"] if meta["has_subgrid"] else None
        valid_tris_sub = zf["valid_tris_sub"] if meta["has_subgrid"] else None
        rain_cell_idx = zf["rain_cell_idx"] if meta["has_rain_cell"] else None

    inset_shape = tuple(valid_sub.shape) if valid_sub is not None else None
    free_surf_idx = meta["free_surf_idx"]
    bottom_idx = meta["bottom_idx"]
    depth_idx = meta["depth_idx"]
    runoff_idx = meta["runoff_idx"]
    needed_vars = meta["needed_vars"]

    tpl_specs = {}
    for tpl_name, tpl_cfg in cfg["templates"].items():
        style_info = parse_qml_colormap(tpl_cfg["qml"])
        wpal = build_webgl_palette_rgba256(style_info)
        ds_low = (tpl_cfg.get("dataset") or "").lower()
        is_depth_tpl = "depth" in ds_low or "hauteur" in ds_low or "hwh" in tpl_name.lower()
        is_flow_tpl = "flowrate" in ds_low or "debit" in ds_low or "hsf" in tpl_name.lower()
        tpl_specs[tpl_name] = {
            "var_idx": meta["tpl_var_idx"][tpl_name],
            "boundaries": wpal["boundaries"],
            "min_visible": wpal["min_visible"],
            "n_finite": wpal["n_finite"],
            "buckets": wpal["buckets"],
            "is_depth": is_depth_tpl,
            "is_flow": is_flow_tpl,
            "apply_etape8": (is_depth_tpl or is_flow_tpl) and (z_clean is not None) and (hole_mask is not None),
            "apply_oh_fallback": (is_depth_tpl or is_flow_tpl) and (z_clean is None) and (tpl_name in base_oh_map),
            "base_oh": base_oh_map.get(tpl_name),
        }

    rain_specs = {}
    if runoff_idx is not None and valid_sub is not None:
        for rkey, rmode in (("ACC_RUNOFF", "acc"), ("RUNOFF", "runoff_step")):
            rpal = build_mf_palette(rmode)
            rdir = os.path.join(out_dir, "overlays", rkey)
            os.makedirs(rdir, exist_ok=True)
            rain_specs[rkey] = {**rpal, "ov_dir": rdir}
    if rain_data is not None and rain_cell_idx is not None and valid_sub is not None:
        rpal = build_mf_palette("rain_inst")
        rdir = os.path.join(out_dir, "overlays", "PLUIE_BRUTE")
        os.makedirs(rdir, exist_ok=True)
        rain_specs["PLUIE_BRUTE"] = {**rpal, "ov_dir": rdir}

    t0_dt = datetime.fromisoformat(meta["t0_iso"])
    frames_meta = []
    frames_b64 = {k: [] for k in tpl_specs}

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

        for frame_idx in range(start_idx, end_idx):
            idx = frame_idx + 1
            t_sec, vals_by_var = read_serafin_frame_at(
                fh, data_start, frame_bytes, header, frame_idx, needed_vars
            )
            if t_sec is None:
                break

            dt_cur = t0_dt + timedelta(seconds=float(t_sec))
            dt_str = dt_cur.strftime("%d/%m/%Y %H:%M")
            frames_meta.append(
                {
                    "idx": idx,
                    "t_sec": round(float(t_sec), 1),
                    "t_h": round(float(t_sec) / 3600.0, 4),
                    "t_utc_sec": _dt_to_utc_epoch(dt_cur),
                    "dt_str": dt_str,
                }
            )

            fs_vals = vals_by_var[free_surf_idx][orig_node_idx] if free_surf_idx is not None else None
            bot_vals = vals_by_var[bottom_idx][orig_node_idx] if bottom_idx is not None else None
            depth_vals = vals_by_var[depth_idx][orig_node_idx] if depth_idx is not None else None

            for tpl_name, spec in tpl_specs.items():
                sampled = vals_by_var[spec["var_idx"]][orig_node_idx].astype(np.float64, copy=True)
                if spec["apply_etape8"]:
                    if spec["is_depth"]:
                        sampled = apply_etape8_antihole(
                            sampled, z_clean, hole_mask, fs_vals=fs_vals, bottom_vals=bot_vals
                        )
                    elif spec["is_flow"]:
                        sampled = apply_etape8_antihole_hsf(
                            sampled, depth_vals, z_clean, hole_mask, fs_vals=fs_vals, bottom_vals=bot_vals
                        )
                elif spec["apply_oh_fallback"]:
                    sampled[oh_mask] = np.maximum(0.0, sampled[oh_mask] - spec["base_oh"])

                q_u8 = quantize_nodal_to_uint8(
                    sampled, spec["boundaries"], spec["min_visible"], spec["n_finite"], spec["buckets"]
                )
                frames_b64[tpl_name].append(
                    base64.b64encode(zlib.compress(q_u8.tobytes(), level=6)).decode("ascii")
                )

            if "ACC_RUNOFF" in rain_specs and runoff_idx is not None:
                acc_node = vals_by_var[runoff_idx] * 1000.0
                step_node = (
                    np.zeros_like(acc_node)
                    if prev_acc_vals is None
                    else np.maximum(0.0, acc_node - prev_acc_vals)
                )
                prev_acc_vals = acc_node.copy()

                acc_elem = acc_node[ikle].mean(axis=1)[valid_tris_sub]
                step_elem = step_node[ikle].mean(axis=1)[valid_tris_sub]

                sp_acc = rain_specs["ACC_RUNOFF"]
                u8_acc = classify_to_uint8(
                    acc_elem, valid_sub, inset_shape, sp_acc["boundaries"], sp_acc["min_visible"]
                )
                save_indexed_png(
                    u8_acc, sp_acc["palette_768"], os.path.join(sp_acc["ov_dir"], f"frame_{idx:05d}.png")
                )

                sp_step = rain_specs["RUNOFF"]
                u8_step = classify_to_uint8(
                    step_elem, valid_sub, inset_shape, sp_step["boundaries"], sp_step["min_visible"]
                )
                save_indexed_png(
                    u8_step, sp_step["palette_768"], os.path.join(sp_step["ov_dir"], f"frame_{idx:05d}.png")
                )

            if "PLUIE_BRUTE" in rain_specs and rain_data is not None:
                r_idx = int(np.searchsorted(rain_data["t_sec"], t_sec, side="left"))
                r_idx = max(0, min(r_idx, rain_data["n_steps"] - 1))
                r_valid = rain_data["int_mmh"][r_idx][rain_cell_idx][valid_sub]
                sp_pl = rain_specs["PLUIE_BRUTE"]
                u8_pl = classify_to_uint8(
                    r_valid, valid_sub, inset_shape, sp_pl["boundaries"], sp_pl["min_visible"]
                )
                save_indexed_png(
                    u8_pl, sp_pl["palette_768"], os.path.join(sp_pl["ov_dir"], f"frame_{idx:05d}.png")
                )

            if idx % 20 == 0 or idx == end_idx:
                print(f"[Python] WebGL frame {idx} ({dt_str})", flush=True)

    return {"frames_meta": frames_meta, "frames_b64": frames_b64}


DASHBOARD_HTML_TEMPLATE = """<!DOCTYPE html>
<html lang="fr">
<head>
<meta charset="utf-8" />
<meta name="viewport" content="width=device-width, initial-scale=1.0" />
<title>__PAGE_TITLE__</title>
<link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css" />
<script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>
<script src="dashboard_data.js"></script>
<style>
  :root {
    --bg: #0f172a;
    --panel: #1e293b;
    --border: #334155;
    --text: #f1f5f9;
    --muted: #94a3b8;
    --accent: #38bdf8;
    --danger: #e31a1c;
    --ok: #33a02c;
  }
  * { box-sizing: border-box; margin: 0; padding: 0; }
  html, body { height: 100%; font-family: "Segoe UI", system-ui, -apple-system, sans-serif; background: var(--bg); color: var(--text); overflow: hidden; }
  .app { display: flex; flex-direction: column; height: 100vh; }

  .topbar {
    display: grid; grid-template-columns: minmax(0, 1fr) auto minmax(0, 1fr); align-items: center;
    padding: 4px 14px; background: #ffffff; color: #0f172a;
    border-bottom: 2px solid #cbd5e1; min-height: 58px; gap: 12px; z-index: 1000;
  }
  .topbar-left { display: flex; align-items: center; justify-content: flex-start; gap: 10px; min-width: 0; }
  .topbar-logo-primary { height: 50px; max-height: 50px; width: auto; max-width: 280px; object-fit: contain; flex-shrink: 0; display: block; }
  .topbar-logo { max-height: 44px; width: auto; object-fit: contain; flex-shrink: 0; display: block; }
  .topbar-title { text-align: center; font-weight: 700; font-size: 13px; line-height: 1.28; white-space: pre-line; padding: 0 8px; }
  .topbar-right { display: flex; align-items: center; justify-content: flex-end; gap: 12px; min-width: 0; }
  .time-badge {
    position: absolute; bottom: 22px; left: 50%; transform: translateX(-50%); z-index: 860;
    font-family: "Consolas", monospace; font-size: 15px; font-weight: 700;
    background: rgba(15, 23, 42, 0.92); color: #f8fafc; padding: 5px 12px; border-radius: 7px;
    border: 1px solid rgba(255, 255, 255, 0.25); box-shadow: 0 3px 10px rgba(0, 0, 0, 0.35);
    white-space: nowrap; pointer-events: none;
  }

  .toolbar {
    display: flex; flex-wrap: wrap; align-items: center; gap: 14px;
    padding: 6px 14px; background: var(--panel); border-bottom: 1px solid var(--border);
    font-size: 12px;
  }
  .tb-group { display: flex; align-items: center; gap: 6px; }
  .tb-label { color: var(--muted); font-weight: 600; }
  select, button.tb-btn {
    background: #0f172a; color: var(--text); border: 1px solid var(--border);
    border-radius: 5px; padding: 4px 8px; font-size: 12px; cursor: pointer;
  }
  button.tb-btn.active { background: #0284c7; border-color: #38bdf8; color: #fff; }
  button.tb-btn:hover { border-color: var(--accent); }
  input[type="range"] { accent-color: var(--accent); cursor: pointer; }

  .workspace { display: flex; flex: 1; min-height: 0; position: relative; }
  .maps-wrap { display: flex; flex: 1; min-width: 0; height: 100%; gap: 2px; background: var(--border); }
  .map-pane { position: relative; flex: 1; min-width: 0; height: 100%; background: #ffffff; }
  .map-pane.hidden { display: none; }
  .leaflet-container { width: 100%; height: 100%; background: #f8fafc; }
  .leaflet-image-layer.crisp-overlay { image-rendering: pixelated; image-rendering: crisp-edges; }
  .gl-overlay { position: absolute; left: 0; top: 0; pointer-events: none; }
  .basemap-bw .leaflet-tile-pane { filter: grayscale(100%) brightness(1.08) contrast(0.92); }

  .map-badge {
    position: absolute; top: 10px; left: 52px; z-index: 700;
    background: rgba(15, 23, 42, 0.85); color: #fff; font-weight: 700; font-size: 12px;
    padding: 4px 10px; border-radius: 5px; border: 1px solid rgba(255,255,255,0.2); pointer-events: none;
  }
  .map-legend {
    position: absolute; top: 10px; right: 10px; z-index: 700;
    background: rgba(255, 255, 255, 0.94); color: #0f172a;
    border-radius: 6px; padding: 7px 10px; box-shadow: 0 2px 8px rgba(0,0,0,0.25);
    font-size: 11px; max-height: 46%; overflow-y: auto; border: 1px solid #cbd5e1;
  }
  .leg-title { font-weight: 700; margin-bottom: 4px; font-size: 11.5px; }
  .leg-row { display: flex; align-items: center; gap: 6px; margin-bottom: 2px; white-space: nowrap; }
  .leg-swatch { width: 13px; height: 9px; border: 1px solid #555; flex-shrink: 0; }
  .leg-dots { display: inline-flex; align-items: center; gap: 3px; width: 20px; justify-content: center; }
  .dot-r { width: 9px; height: 9px; border-radius: 50%; background: #e31a1c; border: 1px solid #fff; box-shadow: 0 0 1px #000; }
  .dot-g { width: 6px; height: 6px; border-radius: 50%; background: #33a02c; border: 1px solid #fff; box-shadow: 0 0 1px #000; }

  .side-drawer {
    width: 280px; background: var(--panel); border-left: 1px solid var(--border);
    display: flex; flex-direction: column; min-height: 0;
  }
  .side-drawer.collapsed { display: none; }
  .side-hdr { padding: 8px 10px; font-weight: 700; font-size: 12px; border-bottom: 1px solid var(--border); display: flex; justify-content: space-between; align-items: center; }
  .interv-list { flex: 1; overflow-y: auto; padding: 6px; display: flex; flex-direction: column; gap: 4px; }
  .interv-item {
    background: #0f172a; border: 1px solid var(--border); border-radius: 5px;
    padding: 6px 8px; font-size: 11px; cursor: pointer; transition: border-color .15s;
  }
  .interv-item:hover { border-color: var(--accent); }
  .interv-dt { font-weight: 700; color: var(--accent); }
  .interv-sub { color: var(--muted); white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }

  .dock {
    background: var(--panel); border-top: 1px solid var(--border);
    padding: 8px 14px; display: flex; align-items: center; gap: 14px; z-index: 900;
  }
  .play-controls { display: flex; align-items: center; gap: 6px; }
  .ctrl-btn {
    background: #0f172a; color: #fff; border: 1px solid var(--border);
    border-radius: 6px; padding: 6px 10px; font-size: 13px; cursor: pointer;
  }
  .ctrl-btn.primary { background: #0284c7; border-color: #38bdf8; font-weight: 700; min-width: 44px; }
  .ctrl-btn:hover { border-color: var(--accent); }
  .timeline-box { flex: 1; display: flex; flex-direction: column; gap: 4px; min-width: 240px; }
  .timeline-meta { display: flex; justify-content: space-between; align-items: center; gap: 10px; font-size: 11px; color: var(--muted); flex-wrap: wrap; }
  .win-box { display: inline-flex; align-items: center; gap: 5px; }
  .win-box select { padding: 2px 6px; font-size: 11px; }

  .hyeto-card {
    position: absolute; bottom: 14px; right: 14px; z-index: 825;
    width: 370px; background: rgba(255, 255, 255, 0.96); color: #0f172a;
    border-radius: 7px; border: 1px solid #cbd5e1; box-shadow: 0 3px 12px rgba(0,0,0,0.28);
    overflow: hidden;
  }
  .hyeto-card.large { width: 590px; }
  .hyeto-hdr {
    display: flex; align-items: center; justify-content: space-between; gap: 6px;
    padding: 4px 8px; background: #f1f5f9; border-bottom: 1px solid #cbd5e1;
    font-size: 11px; font-weight: 700; color: #0f172a;
  }
  .hyeto-hdr-btns { display: flex; gap: 4px; }
  .mini-icon-btn {
    background: #fff; color: #0f172a; border: 1px solid #94a3b8; border-radius: 4px;
    padding: 1px 6px; font-size: 11px; font-weight: 700; cursor: pointer;
  }
  .mini-icon-btn:hover { border-color: #0284c7; color: #0284c7; }
  .hyeto-canvas-wrap { width: 100%; height: 128px; position: relative; }
  .hyeto-card.large .hyeto-canvas-wrap { height: 235px; }
  .hyeto-card.collapsed .hyeto-canvas-wrap { display: none; }
  #hyetoCanvas { width: 100%; height: 100%; display: block; cursor: crosshair; }

  .ctrl-badge {
    font-size: 11px; font-weight: 600; padding: 3px 8px; border-radius: 5px;
    background: #0f172a; color: var(--muted); border: 1px solid var(--border);
    transition: all .12s;
  }
  .ctrl-badge.active { background: #0284c7; color: #fff; border-color: #38bdf8; box-shadow: 0 0 8px rgba(56,189,248,0.45); }

  .floating-popover {
    position: absolute; top: 96px; right: 14px; z-index: 950;
    background: rgba(30, 41, 59, 0.98); color: var(--text);
    border: 1px solid var(--accent); border-radius: 8px; padding: 10px 12px;
    box-shadow: 0 8px 24px rgba(0,0,0,0.45); min-width: 340px; max-width: 460px;
    display: none; flex-direction: column; gap: 8px; font-size: 12px;
  }
  .floating-popover.open { display: flex; }
  .pop-hdr { display: flex; justify-content: space-between; align-items: center; font-weight: 700; border-bottom: 1px solid var(--border); padding-bottom: 5px; }
  .offset-row { display: grid; grid-template-columns: 1fr 78px 36px; gap: 6px; align-items: center; }
  .offset-row input[type="number"] {
    background: #0f172a; color: var(--text); border: 1px solid var(--border);
    border-radius: 4px; padding: 3px 5px; font-size: 12px; width: 100%;
  }
  .eff-dt { grid-column: 1 / -1; font-size: 10.5px; color: var(--accent); font-family: "Consolas", monospace; margin-top: -4px; }
  .export-progress-wrap { width: 100%; height: 8px; background: #0f172a; border-radius: 4px; overflow: hidden; border: 1px solid var(--border); }
  .export-progress-bar { width: 0%; height: 100%; background: #38bdf8; transition: width .1s; }

  .rain-mini-card {
    position: absolute; bottom: 36px; left: 12px; z-index: 820;
    background: rgba(255, 255, 255, 0.96); color: #0f172a;
    border: 1px solid #cbd5e1; border-radius: 7px; padding: 6px 8px;
    box-shadow: 0 3px 12px rgba(0, 0, 0, 0.28);
    display: none; flex-direction: column; gap: 5px; pointer-events: auto;
  }
  .rain-mini-hdr {
    display: flex; align-items: center; justify-content: space-between; gap: 8px;
    background: #f1f5f9; border-bottom: 1px solid #cbd5e1; margin: -6px -8px 2px -8px;
    padding: 4px 8px; border-radius: 6px 6px 0 0;
  }
  .rain-mini-body { display: flex; gap: 8px; align-items: stretch; }
  .rain-mini-card.collapsed .rain-mini-body { display: none; }
  .rain-mini-card.collapsed .rain-mini-hdr { margin-bottom: -6px; border-bottom: none; border-radius: 6px; }
  .rain-mini-main { display: flex; flex-direction: column; align-items: center; gap: 4px; }
  .rain-mini-title { font-weight: 700; font-size: 11px; color: #0f172a; white-space: nowrap; }
  .rain-mini-box {
    position: relative; width: 175px; height: 140px;
    background: #f8fafc; border: 1px solid #94a3b8; border-radius: 4px; overflow: hidden;
  }
  .rain-mini-box img, .rain-mini-box svg {
    position: absolute; inset: 0; width: 100%; height: 100%; display: block;
  }
  .rain-mini-box img { z-index: 1; image-rendering: pixelated; image-rendering: crisp-edges; }
  .rain-mini-box svg { z-index: 5; pointer-events: none; }
  .rain-mini-north {
    position: absolute; top: 4px; left: 4px; z-index: 6; pointer-events: none;
    background: rgba(255, 255, 255, 0.9); color: #0f172a; border: 1px solid #94a3b8;
    border-radius: 3px; padding: 1px 4px; font-size: 9px; font-weight: 800; line-height: 1.1;
  }
  .rain-mini-leg {
    font-size: 9.5px; display: flex; flex-direction: column; justify-content: center;
    max-height: 175px; overflow-y: auto; border-left: 1px solid #e2e8f0; padding-left: 7px;
  }
  .rain-mini-card.large .rain-mini-leg { max-height: 320px; font-size: 10.5px; }
  .map-legend.gauge-leg { top: 90px; left: 10px; right: auto; max-height: 44%; }
  .gauge-pin { display: flex; align-items: center; gap: 3px; pointer-events: auto; }
  .gauge-lbl {
    background: rgba(15, 23, 42, 0.86); color: #fff; padding: 1px 4px;
    border-radius: 3px; font-size: 10px; font-weight: 700; white-space: nowrap;
    border: 1px solid rgba(255,255,255,0.25);
  }
</style>
</head>
<body>
<div class="app">
  <header class="topbar">
    <div class="topbar-left" id="logoWrap"></div>
    <div class="topbar-title" id="evtTitle"></div>
    <div class="topbar-right" id="logoWrapRight"></div>
  </header>

  <div class="toolbar">
    <div class="tb-group">
      <span class="tb-label">Vue :</span>
      <button class="tb-btn active" data-view="both">Cote a cote</button>
      <button class="tb-btn" data-view="HWH">HWH seul</button>
      <button class="tb-btn" data-view="HSF">HSF seul</button>
    </div>
    <div class="tb-group">
      <span class="tb-label">Fond :</span>
      <select id="basemapSelect">
        <option value="ign_ortho" selected>IGN Ortho 20 cm</option>
        <option value="ign_plan_hd">Plan IGN HD (WMS)</option>
        <option value="ign_plan">Plan IGN v2</option>
        <option value="ign_lidar_hd">MNT LiDAR HD (Ombrage IGN)</option>
        <option value="none">Fond blanc (hors-ligne)</option>
      </select>
      <button class="tb-btn active" id="btnBasemapBW" title="Basculer Noir &amp; Blanc / Couleur">N&amp;B</button>
      <span class="tb-label">Opac. fond :</span>
      <input type="range" id="basemapOpacitySlider" min="0" max="100" value="100" style="width:70px;" />
      <span id="basemapOpacityVal">100%</span>
    </div>
    <div class="tb-group">
      <span class="tb-label">Opacite :</span>
      <input type="range" id="opacitySlider" min="0" max="100" value="85" style="width:85px;" />
      <span id="opacityVal">85%</span>
    </div>
    <div class="tb-group" id="meshControlsGroup">
      <button class="tb-btn" id="btnToggleMesh" title="Afficher/masquer les aretes du maillage">Maillage</button>
      <input type="range" id="meshOpacitySlider" min="0" max="100" value="35" style="width:70px;" title="Opacite du maillage" />
      <span id="meshOpacityVal">35%</span>
    </div>
    <div class="tb-group">
      <span class="tb-label">Pluie/Runoff :</span>
      <select id="rainLayerSelect">
        <option value="none" selected>Aucun</option>
      </select>
      <select id="rainTargetSelect" title="Emplacement de la couche Pluie/Runoff">
        <option value="mini" selected>Miniature (bas-gauche)</option>
        <option value="HSF">Sur HSF (gauche)</option>
        <option value="HWH">Sur HWH (droite)</option>
        <option value="both">Sur les 2 cartes</option>
      </select>
      <span class="tb-label">Opac. pluie :</span>
      <input type="range" id="rainOpacitySlider" min="0" max="100" value="75" style="width:65px;" />
      <span id="rainOpacityVal">75%</span>
    </div>
    <div class="tb-group" id="gaugesControlsGroup" style="display:none;">
      <button class="tb-btn active" id="btnToggleGauges" title="Afficher/masquer les pluviometres">Pluvios (<span id="gaugesCount">0</span>)</button>
      <span id="gaugeSourceBtns" class="tb-group" style="gap:3px;"></span>
    </div>
    <div class="tb-group">
      <span class="tb-label">Vitesse :</span>
      <select id="speedSelect">
        <option value="0.25">0.25x</option>
        <option value="0.5">0.5x</option>
        <option value="1" selected>1x</option>
        <option value="2">2x</option>
        <option value="4">4x</option>
        <option value="8">8x</option>
      </select>
    </div>
    <div class="tb-group">
      <button class="tb-btn" id="btnFitZoom">Recadrer BV</button>
      <span class="ctrl-badge" id="ctrlZoomBadge" title="Maintenir Ctrl + molette (ou +/-) pour un zoom fin par pas de 0.1">Zoom fin (Ctrl)</span>
      <button class="tb-btn" id="btnTzMode" title="Basculer affichage UTC / Europe/Paris">Heure: UTC</button>
      <button class="tb-btn" id="btnToggleOffsets" title="Decalage temporel independant par couche">Synchro / Offsets</button>
      <button class="tb-btn" id="btnToggleInterv">Interventions (<span id="intervCount">0</span>)</button>
      <button class="tb-btn" id="btnExportVideo" title="Exporter la vue actuelle en video MP4/WebM">Exporter video</button>
      <button class="tb-btn active" id="btnRememberState" title="Memoriser automatiquement les parametres pour la prochaine ouverture">Memoriser: ON</button>
      <button class="tb-btn" id="btnResetState" title="Effacer les parametres memorises et recharger les reglages par defaut">Reinit.</button>
    </div>
  </div>

  <div class="floating-popover" id="offsetsPanel">
    <div class="pop-hdr">
      <span>Decalage temporel par couche (h)</span>
      <div>
        <button class="tb-btn" id="btnResetAllOffsets">0 h</button>
        <button class="tb-btn" id="btnCloseOffsets">x</button>
      </div>
    </div>
    <div class="offset-row">
      <label for="offsetHydInput">Hydraulique (HSF / HWH)</label>
      <input type="number" id="offsetHydInput" min="-12" max="12" step="0.25" value="0" />
      <button class="tb-btn" data-reset-offset="hyd">0h</button>
      <div class="eff-dt" id="effHydDt">Effectif : --</div>
    </div>
    <div class="offset-row">
      <label for="offsetRainInput">Pluie / Runoff (.res)</label>
      <input type="number" id="offsetRainInput" min="-12" max="12" step="0.25" value="0" />
      <button class="tb-btn" data-reset-offset="rain">0h</button>
      <div class="eff-dt" id="effRainDt">Effectif : --</div>
    </div>
    <div class="offset-row">
      <label for="offsetRadarInput">Radar etendu (ANTILOPE / GRIB)</label>
      <input type="number" id="offsetRadarInput" min="-12" max="12" step="0.25" value="0" />
      <button class="tb-btn" data-reset-offset="radar">0h</button>
      <div class="eff-dt" id="effRadarDt">Effectif : --</div>
    </div>
    <div class="offset-row">
      <label for="offsetGaugesInput">Pluviometres (MF / StatIC)</label>
      <input type="number" id="offsetGaugesInput" min="-12" max="12" step="0.25" value="0" />
      <button class="tb-btn" data-reset-offset="gauges">0h</button>
      <div class="eff-dt" id="effGaugesDt">Effectif : --</div>
    </div>
    <div class="offset-row">
      <label for="offsetObsInput">Interventions / Observations</label>
      <input type="number" id="offsetObsInput" min="-12" max="12" step="0.25" value="0" />
      <button class="tb-btn" data-reset-offset="obs">0h</button>
      <div class="eff-dt" id="effObsDt">Effectif : --</div>
    </div>
  </div>

  <div class="floating-popover" id="videoExportPanel">
    <div class="pop-hdr">
      <span>Exporter une video (vue &amp; zoom actuels)</span>
      <button class="tb-btn" id="btnCloseVideoExport">x</button>
    </div>
    <div class="tb-group" style="justify-content:space-between;">
      <span class="tb-label">Cadence (FPS) :</span>
      <select id="exportFpsSelect">
        <option value="2">2 fps</option>
        <option value="5" selected>5 fps</option>
        <option value="10">10 fps</option>
        <option value="15">15 fps</option>
      </select>
    </div>
    <div class="tb-group" style="justify-content:space-between;">
      <span class="tb-label">Resolution :</span>
      <select id="exportQualitySelect">
        <option value="1920" selected>Full HD (1920px, 16 Mbps)</option>
        <option value="2560">Ultra HD / 2K (2560px, 24 Mbps)</option>
        <option value="0">Ecran natif (1x, 12 Mbps)</option>
      </select>
    </div>
    <div style="font-size:11px; color:var(--muted);">
      Enregistre la fenetre debut -&gt; fin avec les panneaux visibles et le fond de carte.
    </div>
    <div class="export-progress-wrap"><div class="export-progress-bar" id="videoExportProgress"></div></div>
    <div id="videoExportStatus" style="font-size:11px; color:var(--accent);">Pret</div>
    <a id="videoDownloadLink" class="tb-btn active" style="display:none;text-align:center;text-decoration:none;" download>Telecharger la video</a>
    <div class="tb-group" style="justify-content:flex-end;">
      <button class="tb-btn" id="btnCancelVideoExport" style="display:none;">Annuler</button>
      <button class="tb-btn active" id="btnStartVideoExport">Demarrer export</button>
    </div>
  </div>

  <div class="workspace">
    <div class="maps-wrap" id="mapsWrap"></div>
    <div class="time-badge" id="timeDisplay">--/--/---- --:--</div>
    <div class="rain-mini-card" id="rainMiniCard">
      <div class="rain-mini-hdr">
        <span class="rain-mini-title" id="rainMiniTitle">Pluie / Radar</span>
        <div class="hyeto-hdr-btns">
          <button class="mini-icon-btn" id="btnRainMiniSize" title="Agrandir / Reduire la miniature">&#x2922;</button>
          <button class="mini-icon-btn" id="btnRainMiniToggle" title="Replier / Afficher la miniature">&minus;</button>
        </div>
      </div>
      <div class="rain-mini-body">
        <div class="rain-mini-main">
          <div class="rain-mini-box" id="rainMiniBox">
            <img id="rainMiniImg" alt="" />
            <svg id="rainMiniSvg" viewBox="0 0 100 100" preserveAspectRatio="none"></svg>
            <div class="rain-mini-north" id="rainMiniNorth">N &#8593;</div>
          </div>
        </div>
        <div class="rain-mini-leg" id="rainMiniLegend"></div>
      </div>
    </div>
    <div class="hyeto-card" id="hyetoCard">
      <div class="hyeto-hdr">
        <span>Hyetogramme (Brut Cyan / Net Magenta)</span>
        <div class="hyeto-hdr-btns">
          <button class="mini-icon-btn" id="btnHyetoSize" title="Agrandir / Reduire le hyetogramme">&#x2922;</button>
          <button class="mini-icon-btn" id="btnHyetoToggle" title="Replier / Afficher le hyetogramme">&minus;</button>
        </div>
      </div>
      <div class="hyeto-canvas-wrap" id="hyetoCanvasWrap">
        <canvas id="hyetoCanvas" title="Cliquer pour sauter a un instant"></canvas>
      </div>
    </div>
    <aside class="side-drawer collapsed" id="intervDrawer">
      <div class="side-hdr">
        <span>Interventions (cliquer = centrer)</span>
        <button class="tb-btn" id="btnCloseInterv">x</button>
      </div>
      <div class="interv-list" id="intervList"></div>
    </aside>
  </div>

  <footer class="dock">
    <div class="play-controls">
      <button class="ctrl-btn" id="btnFirst" title="Debut">|&lt;</button>
      <button class="ctrl-btn" id="btnPrev" title="Pas precedent (Fleche gauche)">&lt;</button>
      <button class="ctrl-btn primary" id="btnPlay" title="Lecture / Pause (Espace)">&#9654;</button>
      <button class="ctrl-btn" id="btnNext" title="Pas suivant (Fleche droite)">&gt;</button>
      <button class="ctrl-btn" id="btnLast" title="Fin">&gt;|</button>
    </div>
    <div class="timeline-box">
      <div class="timeline-meta">
        <span class="win-box">Debut: <select id="winStartSelect"></select></span>
        <span id="frameCounter">Pas 1 / 1</span>
        <span id="hourCounter">t = 0.00 h</span>
        <span class="win-box">Fin: <select id="winEndSelect"></select></span>
      </div>
      <input type="range" id="timeSlider" min="0" max="0" value="0" />
    </div>
  </footer>
</div>

<script>
(function() {
  const D = window.DASHBOARD_DATA;
  if (!D) { alert("Donnees dashboard introuvables"); return; }

  function computeEqualAreaLogoSize(natW, natH, targetArea = 2200, minH = 24, maxH = 44, maxW = 150) {
    if (!natW || !natH || natW <= 0 || natH <= 0) return { w: 40, h: 40 };
    const ar = natW / natH;
    let h = Math.sqrt(targetArea / ar);
    h = Math.max(minH, Math.min(maxH, h));
    let w = h * ar;
    if (w > maxW) {
      w = maxW;
      h = w / ar;
    }
    return { w, h };
  }
  function applyLogoSize(el) {
    if (!el || !el.naturalWidth || !el.naturalHeight) return;
    const s = computeEqualAreaLogoSize(el.naturalWidth, el.naturalHeight);
    el.style.width = s.w.toFixed(1) + "px";
    el.style.height = s.h.toFixed(1) + "px";
  }

  document.getElementById("evtTitle").textContent = D.titre_evt || "Cartino2D Dashboard";
  const logoUris = (Array.isArray(D.logo_data_uris) && D.logo_data_uris.length)
    ? D.logo_data_uris
    : (D.logo_data_uri ? [D.logo_data_uri] : []);
  const logoWrapEl = document.getElementById("logoWrap");
  const logoWrapRightEl = document.getElementById("logoWrapRight");
  const validLogos = logoUris.filter(Boolean);
  validLogos.forEach((uri, idx) => {
    const img = document.createElement("img");
    if (idx === 0) {
      img.className = "topbar-logo-primary";
      img.src = uri;
      logoWrapEl.appendChild(img);
    } else {
      img.className = "topbar-logo";
      img.addEventListener("load", () => applyLogoSize(img));
      img.src = uri;
      (logoWrapRightEl || logoWrapEl).appendChild(img);
      if (img.complete && img.naturalWidth > 0) applyLogoSize(img);
    }
  });

  const tplKeys = Object.keys(D.templates);
  const rainKeys = Object.keys(D.rain_layers || {});
  const isWebGL = (D.render_mode === "webgl" && !!D.webgl);
  const mapsWrap = document.getElementById("mapsWrap");
  const maps = {};
  const baseLayers = {};
  const ovActive = {};
  const ovStandby = {};
  const rainActive = {};
  const rainStandby = {};
  const glState = {};
  const markerPools = {};
  let currentOpacity = 0.85;
  let basemapOpacity = 1.0;
  let basemapBW = true;
  let showMesh = false;
  let meshOpacity = 0.35;
  let activeRainKey = "none";
  let rainTarget = "mini";
  let rainOpacity = 0.75;
  const hasRadarExt = !!(D.radar_ext && D.radar_ext.frames && D.radar_ext.frames.length);
  const hasGauges = !!(D.gauges && D.gauges.stations && D.gauges.stations.length);
  let showGauges = hasGauges;
  const enabledGaugeSources = new Set(hasGauges ? D.gauges.stations.map((s) => s.source) : []);
  const gaugeMarkerPools = {};
  let currentGaugeValues = {};
  let currentGaugeRecordSec = null;
  let offsetHydH = 0.0;
  let offsetRainH = 0.0;
  let offsetRadarH = 0.0;
  let offsetGaugesH = 0.0;
  let offsetObsH = 0.0;
  let tzMode = "utc";
  let winStartIdx = 0;
  let winEndIdx = Math.max(0, D.frames.length - 1);
  let videoExportCancel = false;
  let videoExportRunning = false;
  let lastExportUrl = null;

  const fmtUtc = new Intl.DateTimeFormat("fr-FR", {
    timeZone: "UTC", day: "2-digit", month: "2-digit", year: "numeric",
    hour: "2-digit", minute: "2-digit", hour12: false
  });
  const fmtParis = new Intl.DateTimeFormat("fr-FR", {
    timeZone: "Europe/Paris", day: "2-digit", month: "2-digit", year: "numeric",
    hour: "2-digit", minute: "2-digit", hour12: false
  });
  function getFrameUtcSec(fr) {
    if (!fr) return null;
    if (typeof fr.t_utc_sec === "number") return fr.t_utc_sec;
    if (typeof D.t0_utc_sec === "number") return D.t0_utc_sec + fr.t_sec;
    return null;
  }
  function getPointUtcSec(pt) {
    if (!pt) return null;
    if (typeof pt.t_utc_sec === "number") return pt.t_utc_sec;
    if (typeof D.t0_utc_sec === "number") return D.t0_utc_sec + pt.t_sec;
    return null;
  }
  function formatUtcSec(utcSec, includeSuffix = true) {
    if (utcSec === null || utcSec === undefined || !isFinite(utcSec)) return "--/--/---- --:--";
    const txt = (tzMode === "utc" ? fmtUtc : fmtParis).format(new Date(utcSec * 1000)).replace(",", "");
    return includeSuffix ? txt + (tzMode === "utc" ? " UTC" : " (Paris)") : txt;
  }
  function findNearestFrameIdx(targetSec) {
    if (!D.frames.length) return 0;
    let lo = 0, hi = D.frames.length - 1;
    if (targetSec <= D.frames[lo].t_sec) return lo;
    if (targetSec >= D.frames[hi].t_sec) return hi;
    while (lo <= hi) {
      const mid = (lo + hi) >> 1;
      const vm = D.frames[mid].t_sec;
      if (vm === targetSec) return mid;
      if (vm < targetSec) lo = mid + 1;
      else hi = mid - 1;
    }
    if (lo >= D.frames.length) return D.frames.length - 1;
    if (hi < 0) return 0;
    return Math.abs(D.frames[lo].t_sec - targetSec) < Math.abs(D.frames[hi].t_sec - targetSec) ? lo : hi;
  }
  let syncLock = false;
  let glReady = false;
  const glFrameCache = new Map();

  if (!isWebGL) {
    const mg = document.getElementById("meshControlsGroup");
    if (mg) mg.style.display = "none";
  }

  async function inflateZlibB64(b64) {
    const bin = atob(b64);
    const bytes = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i++) bytes[i] = bin.charCodeAt(i);
    const ds = new DecompressionStream("deflate");
    const writer = ds.writable.getWriter();
    writer.write(bytes);
    writer.close();
    const buf = await new Response(ds.readable).arrayBuffer();
    return new Uint8Array(buf);
  }

  function createWebGLRenderer(mapObj, tplKey, paletteRgba, posF32, idxU32) {
    const glPane = mapObj.createPane("webglPane");
    glPane.style.zIndex = 385;
    glPane.style.pointerEvents = "none";
    const cvs = document.createElement("canvas");
    cvs.className = "gl-overlay";
    glPane.appendChild(cvs);

    const glOpts = { alpha: true, premultipliedAlpha: true, antialias: false, preserveDrawingBuffer: true };
    let gl = cvs.getContext("webgl2", glOpts);
    let isWebGL2 = !!gl;
    if (!gl) {
      gl = cvs.getContext("webgl", glOpts);
      if (!gl || !gl.getExtension("OES_element_index_uint")) {
        return null;
      }
    }

    const vsSrc = `
      attribute vec2 aPos;
      attribute float aVal;
      uniform vec4 uView;
      varying float vVal;
      void main() {
        float nx = ((aPos.x - uView.x) / uView.z) * 2.0 - 1.0;
        float ny = ((aPos.y - uView.y) / uView.w) * 2.0 - 1.0;
        gl_Position = vec4(nx, ny, 0.0, 1.0);
        vVal = aVal;
      }
    `;
    const fsSrc = `
      precision mediump float;
      uniform sampler2D uPalette;
      uniform float uOpacity;
      uniform float uWireMode;
      varying float vVal;
      void main() {
        if (uWireMode > 0.5) {
          gl_FragColor = vec4(0.12 * uOpacity, 0.16 * uOpacity, 0.24 * uOpacity, uOpacity);
          return;
        }
        float idx = floor(vVal * 255.0 + 0.5);
        if (idx < 0.5) discard;
        vec4 col = texture2D(uPalette, vec2((idx + 0.5) / 256.0, 0.5));
        if (col.a < 0.01) discard;
        gl_FragColor = vec4(col.rgb * uOpacity, uOpacity);
      }
    `;
    function compileSh(type, src) {
      const sh = gl.createShader(type);
      gl.shaderSource(sh, src);
      gl.compileShader(sh);
      return sh;
    }
    const prog = gl.createProgram();
    gl.attachShader(prog, compileSh(gl.VERTEX_SHADER, vsSrc));
    gl.attachShader(prog, compileSh(gl.FRAGMENT_SHADER, fsSrc));
    gl.linkProgram(prog);
    gl.useProgram(prog);

    const posBuf = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, posBuf);
    gl.bufferData(gl.ARRAY_BUFFER, posF32, gl.STATIC_DRAW);
    const aPosLoc = gl.getAttribLocation(prog, "aPos");
    gl.enableVertexAttribArray(aPosLoc);
    gl.vertexAttribPointer(aPosLoc, 2, gl.FLOAT, false, 0, 0);

    const valBuf = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, valBuf);
    gl.bufferData(gl.ARRAY_BUFFER, new Uint8Array(posF32.length / 2), gl.DYNAMIC_DRAW);
    const aValLoc = gl.getAttribLocation(prog, "aVal");
    gl.enableVertexAttribArray(aValLoc);
    gl.vertexAttribPointer(aValLoc, 1, gl.UNSIGNED_BYTE, true, 0, 0);

    const idxBuf = gl.createBuffer();
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, idxBuf);
    gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, idxU32, gl.STATIC_DRAW);

    const wireIdxU32 = new Uint32Array(idxU32.length * 2);
    for (let i = 0, w = 0; i < idxU32.length; i += 3) {
      const a = idxU32[i], b = idxU32[i + 1], c = idxU32[i + 2];
      wireIdxU32[w++] = a; wireIdxU32[w++] = b;
      wireIdxU32[w++] = b; wireIdxU32[w++] = c;
      wireIdxU32[w++] = c; wireIdxU32[w++] = a;
    }
    const wireIdxBuf = gl.createBuffer();
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, wireIdxBuf);
    gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, wireIdxU32, gl.STATIC_DRAW);

    const palTex = gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D, palTex);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.NEAREST);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
    gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
    gl.texImage2D(
      gl.TEXTURE_2D, 0, gl.RGBA, 256, 1, 0, gl.RGBA, gl.UNSIGNED_BYTE, new Uint8Array(paletteRgba)
    );

    const uViewLoc = gl.getUniformLocation(prog, "uView");
    const uOpacityLoc = gl.getUniformLocation(prog, "uOpacity");
    const uWireModeLoc = gl.getUniformLocation(prog, "uWireMode");
    const uPaletteLoc = gl.getUniformLocation(prog, "uPalette");
    gl.uniform1i(uPaletteLoc, 0);

    return {
      gl, cvs, valBuf, idxBuf, wireIdxBuf, prog,
      uViewLoc, uOpacityLoc, uWireModeLoc,
      nIdx: idxU32.length, nWireIdx: wireIdxU32.length, isWebGL2
    };
  }

  function drawWebGL(k) {
    if (!isWebGL || !glReady || !glState[k] || !maps[k]) return;
    const st = glState[k];
    const m = maps[k];
    const sz = m.getSize();
    if (sz.x <= 0 || sz.y <= 0) return;

    const dpr = videoExportRunning
      ? Math.min(2.5, Math.max(window.devicePixelRatio || 1, 2))
      : Math.min(window.devicePixelRatio || 1, 2);
    const cw = Math.max(1, Math.round(sz.x * dpr));
    const ch = Math.max(1, Math.round(sz.y * dpr));
    if (st.cvs.width !== cw || st.cvs.height !== ch) {
      st.cvs.width = cw;
      st.cvs.height = ch;
    }
    st.cvs.style.width = sz.x + "px";
    st.cvs.style.height = sz.y + "px";
    L.DomUtil.setPosition(st.cvs, m.containerPointToLayerPoint([0, 0]));

    const b = m.getBounds();
    const sw = L.CRS.EPSG3857.project(b.getSouthWest());
    const ne = L.CRS.EPSG3857.project(b.getNorthEast());
    const mb = D.webgl.merc_bounds;
    const mSpanX = Math.max(mb[2] - mb[0], 1.0);
    const mSpanY = Math.max(mb[3] - mb[1], 1.0);
    const uMin = (sw.x - mb[0]) / mSpanX;
    const vMin = (sw.y - mb[1]) / mSpanY;
    const uSpan = (ne.x - sw.x) / mSpanX;
    const vSpan = (ne.y - sw.y) / mSpanY;

    const gl = st.gl;
    gl.viewport(0, 0, cw, ch);
    gl.clearColor(0, 0, 0, 0);
    gl.clear(gl.COLOR_BUFFER_BIT);
    gl.useProgram(st.prog);
    gl.uniform4f(st.uViewLoc, uMin, vMin, uSpan, vSpan);

    gl.enable(gl.BLEND);
    gl.blendFunc(gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
    gl.uniform1f(st.uWireModeLoc, 0.0);
    gl.uniform1f(st.uOpacityLoc, currentOpacity);
    gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, st.idxBuf);
    gl.drawElements(gl.TRIANGLES, st.nIdx, gl.UNSIGNED_INT, 0);

    if (showMesh && meshOpacity > 0.005) {
      gl.uniform1f(st.uWireModeLoc, 1.0);
      gl.uniform1f(st.uOpacityLoc, meshOpacity);
      gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, st.wireIdxBuf);
      gl.drawElements(gl.LINES, st.nWireIdx, gl.UNSIGNED_INT, 0);
    }
  }

  const rainSelect = document.getElementById("rainLayerSelect");
  const rainTargetSelect = document.getElementById("rainTargetSelect");
  const rainMiniCard = document.getElementById("rainMiniCard");
  const rainMiniBox = document.getElementById("rainMiniBox");
  const rainMiniSvg = document.getElementById("rainMiniSvg");
  const rainMiniImg = document.getElementById("rainMiniImg");
  const rainMiniTitle = document.getElementById("rainMiniTitle");
  const rainMiniLegend = document.getElementById("rainMiniLegend");

  const RAIN_LABELS = {
    ACC_RUNOFF: "ACC RUNOFF (mm)",
    RUNOFF: "RUNOFF (mm/pas)",
    PLUIE_BRUTE: "Pluie brute (mm/h)"
  };
  const rainBoundsArr = D.rain_bounds_wgs84 || D.bounds_wgs84;
  function rainLayerMetaFor(key) {
    if (key === "RADAR_EXT" && hasRadarExt) return D.radar_ext;
    return (D.rain_layers && D.rain_layers[key]) || null;
  }
  function rainLayerBoundsFor(key) {
    if (key === "RADAR_EXT" && hasRadarExt && D.radar_ext.bounds_wgs84) return D.radar_ext.bounds_wgs84;
    return rainBoundsArr;
  }
  function getRainColorForVal(val, palInfo) {
    if (val === null || val === undefined || !isFinite(val)) return "#94a3b8";
    const b = (palInfo && palInfo.bounds) || [];
    const cols = (palInfo && palInfo.colors) || [];
    if (!b.length || val < b[0]) return "#ffffff";
    for (let i = 0; i < b.length - 1; i++) {
      if (val < b[i + 1]) return cols[i] || "#3385FF";
    }
    return cols[cols.length - 1] || "#FF99FF";
  }
  function findNearestTimeEntry(arr, targetSec, field, maxDiffSec) {
    if (!arr || !arr.length) return null;
    let lo = 0, hi = arr.length - 1;
    if (targetSec <= arr[lo][field]) {
      return Math.abs(arr[lo][field] - targetSec) <= maxDiffSec ? { idx: lo, item: arr[lo] } : null;
    }
    if (targetSec >= arr[hi][field]) {
      return Math.abs(arr[hi][field] - targetSec) <= maxDiffSec ? { idx: hi, item: arr[hi] } : null;
    }
    while (lo <= hi) {
      const mid = (lo + hi) >> 1;
      const v = arr[mid][field];
      if (v === targetSec) return { idx: mid, item: arr[mid] };
      if (v < targetSec) lo = mid + 1;
      else hi = mid - 1;
    }
    const cand = (Math.abs(arr[lo][field] - targetSec) < Math.abs(arr[hi][field] - targetSec)) ? lo : hi;
    return Math.abs(arr[cand][field] - targetSec) <= maxDiffSec ? { idx: cand, item: arr[cand] } : null;
  }
  function makeGaugeLegendHtml(gaugesObj) {
    if (!gaugesObj) return "";
    let h = '<div class="leg-title">' + (gaugesObj.title || "Pluviometres") + '</div>';
    const srcMeta = {
      MF: '<span style="display:inline-block;width:10px;height:10px;border-radius:50%;background:#3385FF;border:1.5px solid #111;"></span> MF',
      EDF: '<span style="display:inline-block;width:10px;height:10px;background:#3385FF;border:1.5px solid #1e3a8a;"></span> EDF',
      Netatmo: '<span style="display:inline-block;width:8px;height:8px;background:#3385FF;border:1.5px solid #475569;transform:rotate(45deg);"></span> Netatmo',
      StatIC: '<span style="display:inline-block;width:10px;height:10px;border-radius:3px;background:#3385FF;border:1.5px solid #166534;"></span> StatIC'
    };
    const activeSrcs = Array.from(new Set((gaugesObj.stations || []).map((s) => s.source)));
    if (activeSrcs.length) {
      h += '<div style="display:flex;flex-wrap:wrap;gap:6px;margin-bottom:4px;font-size:10px;">';
      activeSrcs.forEach((sc) => { h += '<span style="display:inline-flex;align-items:center;gap:3px;">' + (srcMeta[sc] || sc) + '</span>'; });
      h += '</div>';
    }
    for (const item of (gaugesObj.legend || [])) {
      h += '<div class="leg-row"><span class="leg-swatch" style="background:' + item.color + '"></span><span>' + item.label + '</span></div>';
    }
    h += '<div class="leg-row"><span class="leg-swatch" style="background:#ffffff"></span><span>0 (sec)</span></div>';
    h += '<div class="leg-row"><span class="leg-swatch" style="background:#94a3b8"></span><span>? Manquant (null)</span></div>';
    if (gaugesObj.n_netatmo_filtered > 0) {
      h += '<div style="font-size:9.5px;color:#64748b;margin-top:2px;">QC Netatmo filtres : ' + gaugesObj.n_netatmo_filtered + '</div>';
    }
    return h;
  }
  function makeGaugeShapeHtml(source, color, isNull) {
    const sc = String(source || "").toLowerCase();
    const border = sc === "edf" ? "#1e3a8a" : (sc === "netatmo" ? "#475569" : (sc === "static" ? "#166534" : "#111827"));
    const inner = isNull ? '<span style="color:#fff;font-size:9px;font-weight:700;line-height:1;">?</span>' : "";
    let style = "width:12px;height:12px;background:" + color + ";border:2px solid " + border + ";display:flex;align-items:center;justify-content:center;box-shadow:0 1px 3px rgba(0,0,0,0.45);";
    if (sc === "edf") style += "border-radius:1px;";
    else if (sc === "netatmo") style += "width:10px;height:10px;transform:rotate(45deg);border-radius:1px;";
    else if (sc === "static") style += "border-radius:3px;";
    else style += "border-radius:50%;";
    return '<div style="' + style + '">' + inner + '</div>';
  }
  function makeGaugeDivIcon(station, val, showLabel) {
    const isNull = (val === null || val === undefined || !isFinite(val));
    const col = getRainColorForVal(val, D.gauges);
    const shapeHtml = makeGaugeShapeHtml(station.source, col, isNull);
    const lblTxt = isNull ? "?" : (val === 0 ? "0" : val.toFixed(1));
    const lblHtml = showLabel ? '<span class="gauge-lbl">' + lblTxt + '</span>' : "";
    return L.divIcon({
      className: "",
      iconSize: [showLabel ? 52 : 16, 16],
      iconAnchor: [8, 8],
      html: '<div class="gauge-pin">' + shapeHtml + lblHtml + '</div>'
    });
  }

  for (const rk of rainKeys) {
    const opt = document.createElement("option");
    opt.value = rk;
    opt.textContent = RAIN_LABELS[rk] || (D.rain_layers[rk] && D.rain_layers[rk].title) || rk;
    rainSelect.appendChild(opt);
  }
  if (hasRadarExt) {
    const optExt = document.createElement("option");
    optExt.value = "RADAR_EXT";
    optExt.textContent = D.radar_ext.title || "Radar etendu (zone large)";
    rainSelect.appendChild(optExt);
  }
  if (!rainKeys.length && !hasRadarExt) {
    rainSelect.disabled = true;
    rainTargetSelect.disabled = true;
    rainSelect.title = "Variable ACC RUNOFF, pluie_file ou radar_ext_path non disponible";
  }

  function latToMercY(latDeg) {
    const clamped = Math.max(-85.05, Math.min(85.05, latDeg));
    return Math.log(Math.tan(Math.PI * 0.25 + (clamped * Math.PI) / 360.0));
  }

  function updateMiniBoxGeometry(rb) {
    const useB = rb || D.rain_bounds_wgs84 || D.bounds_wgs84;
    const sw = useB[0], ne = useB[1];
    const dLon = Math.max(1e-6, ne[1] - sw[1]);
    const mS = latToMercY(sw[0]);
    const mN = latToMercY(ne[0]);
    const dMercY = Math.max(1e-9, mN - mS);
    const aspect = dMercY / ((dLon * Math.PI) / 180.0);
    const isLarge = rainMiniCard.classList.contains("large");
    const boxW = isLarge ? 320 : 175;
    const boxH = isLarge
      ? Math.max(170, Math.min(320, Math.round(boxW * aspect)))
      : Math.max(105, Math.min(195, Math.round(boxW * aspect)));
    rainMiniBox.style.width = boxW + "px";
    rainMiniBox.style.height = boxH + "px";

    let halos = "";
    let contours = "";
    let minX = 100, maxX = 0, minY = 100, maxY = 0;
    for (const ring of (D.valid_zone_rings || [])) {
      if (!ring.length) continue;
      let d = "";
      ring.forEach((pt, idx) => {
        const x = ((pt[1] - sw[1]) / dLon) * 100.0;
        const y = ((mN - latToMercY(pt[0])) / dMercY) * 100.0;
        if (x < minX) minX = x; if (x > maxX) maxX = x;
        if (y < minY) minY = y; if (y > maxY) maxY = y;
        d += (idx === 0 ? "M" : "L") + x.toFixed(2) + " " + y.toFixed(2) + " ";
      });
      halos += '<path d="' + d + 'Z" fill="rgba(220,38,38,0.18)" stroke="#ffffff" stroke-width="3.8" stroke-linejoin="round" vector-effect="non-scaling-stroke" />';
      contours += '<path d="' + d + 'Z" fill="none" stroke="#dc2626" stroke-width="1.8" stroke-linejoin="round" vector-effect="non-scaling-stroke" />';
    }
    if (maxX >= minX && Math.max(maxX - minX, maxY - minY) < 12.0) {
      const cx = (minX + maxX) * 0.5;
      const cy = (minY + maxY) * 0.5;
      halos += '<circle cx="' + cx.toFixed(2) + '" cy="' + cy.toFixed(2) + '" r="6" fill="none" stroke="#ffffff" stroke-width="3.4" vector-effect="non-scaling-stroke" />';
      contours += '<circle cx="' + cx.toFixed(2) + '" cy="' + cy.toFixed(2) + '" r="6" fill="none" stroke="#dc2626" stroke-width="1.5" vector-effect="non-scaling-stroke" />';
    }
    rainMiniSvg.innerHTML = halos + contours;
  }
  updateMiniBoxGeometry(rainBoundsArr);

  const TILE_URLS = {
    ign_ortho: "https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=HR.ORTHOIMAGERY.ORTHOPHOTOS&STYLE=normal&TILEMATRIXSET=PM&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}&FORMAT=image/jpeg",
    ign_plan_hd: "https://data.geopf.fr/wms-r/wms",
    ign_plan: "https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&TILEMATRIXSET=PM&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}&FORMAT=image/png",
    ign_lidar_hd: "https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=IGNF_LIDAR-HD_MNT_ELEVATION.ELEVATIONGRIDCOVERAGE.SHADOW&STYLE=normal&TILEMATRIXSET=PM&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}&FORMAT=image/png"
  };

  const mapBounds = L.latLngBounds(D.bounds_wgs84[0], D.bounds_wgs84[1]);
  const rainBounds = L.latLngBounds(rainBoundsArr[0], rainBoundsArr[1]);

  function frameUrl(layerKey, frameIdx, fallbackDir) {
    if (D.frames_b64 && D.frames_b64[layerKey]) {
      return D.frames_b64[layerKey][frameIdx] || "";
    }
    const fr = D.frames[frameIdx];
    return fallbackDir + "/frame_" + String(fr.idx).padStart(5, "0") + ".png";
  }

  function makeLegendHtml(tplInfo, includeTemporal) {
    let h = '<div class="leg-title">' + (tplInfo.title || "") + '</div>';
    for (const item of (tplInfo.legend || [])) {
      h += '<div class="leg-row"><span class="leg-swatch" style="background:' + item.color + '"></span><span>' + item.label + '</span></div>';
    }
    if (includeTemporal) {
      for (const tl of (D.temporal_layers || [])) {
        if (tl.mode === "rouge_puis_vert") {
          h += '<div class="leg-row"><span class="leg-dots"><span class="dot-r"></span><span class="dot-g"></span></span><span>' + tl.nom + '</span></div>';
        } else {
          h += '<div class="leg-row"><span class="leg-dots"><span class="dot-r"></span></span><span>' + tl.nom + '</span></div>';
        }
      }
    }
    return h;
  }

  function makeTileLayer(key) {
    if (key === "none") return null;
    if (key === "ign_plan_hd") {
      return L.tileLayer.wms(TILE_URLS.ign_plan_hd, {
        layers: "IGNF_PLAN-IGN-HD",
        format: "image/png",
        transparent: false,
        version: "1.3.0",
        styles: "",
        maxZoom: 21,
        opacity: basemapOpacity,
        crossOrigin: "anonymous",
        attribution: "IGN"
      });
    }
    const url = TILE_URLS[key] || TILE_URLS.ign_ortho;
    const opts = {
      maxNativeZoom: key === "ign_lidar_hd" ? 18 : 19,
      maxZoom: 21,
      opacity: basemapOpacity,
      crossOrigin: "anonymous",
      attribution: "IGN"
    };
    return L.tileLayer(url, opts);
  }

  function getVisibleKeys() {
    return tplKeys.filter((k) => {
      const p = document.getElementById("pane_" + k);
      return p && !p.classList.contains("hidden");
    });
  }

  function syncFrom(srcKey) {
    if (syncLock || !maps[srcKey]) return;
    const srcPane = document.getElementById("pane_" + srcKey);
    if (srcPane && srcPane.classList.contains("hidden")) return;
    syncLock = true;
    try {
      const c = maps[srcKey].getCenter();
      const z = maps[srcKey].getZoom();
      for (const other of tplKeys) {
        if (other !== srcKey && maps[other]) {
          maps[other].setView(c, z, { animate: false, noMoveStart: true });
        }
      }
    } finally {
      syncLock = false;
    }
  }

  tplKeys.forEach((k) => {
    const pane = document.createElement("div");
    pane.className = "map-pane basemap-bw";
    pane.id = "pane_" + k;
    pane.innerHTML = '<div id="map_' + k + '" style="width:100%;height:100%;"></div>' +
      '<div class="map-badge">' + k + '</div>' +
      '<div class="map-legend" id="rainLegend_' + k + '" style="display:none;left:10px;right:auto;bottom:36px;top:auto;"></div>' +
      '<div class="map-legend gauge-leg" id="gaugeLegend_' + k + '" style="display:none;"></div>' +
      '<div class="map-legend">' + makeLegendHtml(D.templates[k], true) + '</div>';
    mapsWrap.appendChild(pane);

    const m = L.map("map_" + k, {
      zoomControl: true,
      preferCanvas: true,
      zoomAnimation: false,
      fadeAnimation: false,
      zoomSnap: 0.05,
      zoomDelta: 0.5,
      wheelPxPerZoomLevel: 140,
      wheelDebounceTime: 60
    });
    const mapContainer = document.getElementById("map_" + k);
    mapContainer.addEventListener("wheel", (e) => {
      if (!e.ctrlKey) return;
      e.preventDefault();
      e.stopPropagation();
      const step = e.deltaY < 0 ? 0.1 : -0.1;
      const ll = m.mouseEventToLatLng(e);
      const nextZ = Math.round((m.getZoom() + step) * 10) / 10;
      m.setZoomAround(ll, nextZ, { animate: false });
    }, { passive: false, capture: true });
    mapContainer.addEventListener("click", (e) => {
      if (!e.ctrlKey) return;
      const zBtn = e.target && e.target.closest ? e.target.closest(".leaflet-control-zoom-in, .leaflet-control-zoom-out") : null;
      if (!zBtn) return;
      e.preventDefault();
      e.stopPropagation();
      const isIn = zBtn.classList.contains("leaflet-control-zoom-in");
      const nextZ = Math.round((m.getZoom() + (isIn ? 0.1 : -0.1)) * 10) / 10;
      m.setZoom(nextZ, { animate: false });
    }, true);
    m.createPane("rainPane");
    m.getPane("rainPane").style.zIndex = 350;
    m.createPane("gaugePane");
    m.getPane("gaugePane").style.zIndex = 660;

    const bl = makeTileLayer("ign_ortho");
    if (bl) bl.addTo(m);
    baseLayers[k] = bl;

    for (const ring of (D.valid_zone_rings || [])) {
      L.polyline(ring, { color: "#111827", weight: 2.0, opacity: 0.9 }).addTo(m);
    }
    L.control.scale({ imperial: false, metric: true }).addTo(m);

    rainActive[k] = L.imageOverlay("", rainBounds, { opacity: 0, pane: "rainPane", className: "crisp-overlay" }).addTo(m);
    rainStandby[k] = L.imageOverlay("", rainBounds, { opacity: 0, pane: "rainPane", className: "crisp-overlay" }).addTo(m);
    if (!isWebGL) {
      const url0 = frameUrl(k, 0, D.templates[k].dir);
      ovActive[k] = L.imageOverlay(url0, mapBounds, { opacity: currentOpacity, className: "crisp-overlay" }).addTo(m);
      ovStandby[k] = L.imageOverlay(url0, mapBounds, { opacity: 0, className: "crisp-overlay" }).addTo(m);
    }

    // Pre-create markers once for smooth timeline scrubbing
    const mPool = [];
    for (const tl of (D.temporal_layers || [])) {
      for (const pt of tl.points) {
        const cm = L.circleMarker([pt.lat, pt.lon], {
          radius: 7, color: "#ffffff", weight: 1.5, fillColor: "#e31a1c", fillOpacity: 0.95
        });
        cm.bindPopup(() => buildMarkerPopupHtml(tl, pt));
        mPool.push({ marker: cm, pt: pt, tl: tl, visible: false, state: "" });
      }
    }
    markerPools[k] = mPool;

    const gPool = [];
    if (hasGauges) {
      for (const st of D.gauges.stations) {
        const gm = L.marker([st.lat, st.lon], {
          pane: "gaugePane",
          icon: makeGaugeDivIcon(st, null, false)
        });
        gm.bindPopup(() => {
          const v = currentGaugeValues ? currentGaugeValues[st.id] : null;
          const vTxt = (v === null || v === undefined || !isFinite(v))
            ? "Manquant (null)"
            : (v.toFixed(2) + " " + (D.gauges.unit || "mm"));
          const tTxt = currentGaugeRecordSec !== null ? formatUtcSec(currentGaugeRecordSec, true) : "--";
          return '<b>' + st.nom + '</b> (' + st.source + ')<br/><b>ID :</b> ' + st.id +
            '<br/><b>Pluie :</b> ' + vTxt + '<br/><b>Pas :</b> ' + tTxt;
        });
        gPool.push({ station: st, marker: gm, visible: false, lastKey: "" });
      }
    }
    gaugeMarkerPools[k] = gPool;

    m.on("move zoom moveend zoomend resize", () => {
      syncFrom(k);
      if (isWebGL) drawWebGL(k);
    });
    m.on("zoomend", () => {
      if (hasGauges) updateGaugeMarkers(currentGaugeRecordSec, true);
    });
    maps[k] = m;
  });

  syncLock = true;
  try {
    tplKeys.forEach((k) => maps[k].fitBounds(mapBounds, { animate: false }));
    if (tplKeys.length > 1) {
      const c0 = maps[tplKeys[0]].getCenter();
      const z0 = maps[tplKeys[0]].getZoom();
      for (let i = 1; i < tplKeys.length; i++) {
        maps[tplKeys[i]].setView(c0, z0, { animate: false, noMoveStart: true });
      }
    }
  } finally {
    syncLock = false;
  }

  function buildMarkerPopupHtml(tl, pt) {
    const uSec = getPointUtcSec(pt);
    const dtTxt = uSec !== null ? formatUtcSec(uSec, true) : pt.dt_str;
    let pop = '<b>' + tl.nom + '</b><br/><b>Date :</b> ' + dtTxt;
    if (pt.attrs) {
      for (const [ak, av] of Object.entries(pt.attrs)) {
        pop += '<br/><b>' + ak + ' :</b> ' + av;
      }
    }
    return pop;
  }

  // Populate side interventions list & window selectors
  const intervListEl = document.getElementById("intervList");
  const intervRows = [];
  let totalInterv = 0;
  for (const tl of (D.temporal_layers || [])) {
    totalInterv += tl.points.length;
    tl.points.forEach((pt) => {
      const div = document.createElement("div");
      div.className = "interv-item";
      const summary = pt.attrs ? Object.values(pt.attrs).slice(0, 3).join(" | ") : "";
      const uSec = getPointUtcSec(pt);
      const dtTxt = uSec !== null ? formatUtcSec(uSec, false) : pt.dt_str;
      div.innerHTML = '<div class="interv-dt">' + dtTxt + '</div><div class="interv-sub">' + summary + '</div>';
      const dtDiv = div.querySelector(".interv-dt");
      intervRows.push({ el: dtDiv, pt: pt });
      div.onclick = () => {
        const bestIdx = findNearestFrameIdx(pt.t_sec - offsetObsH * 3600);
        setFrame(bestIdx);
        syncLock = true;
        try {
          const tz = Math.max(maps[tplKeys[0]].getZoom(), 16);
          for (const k of tplKeys) {
            maps[k].setView([pt.lat, pt.lon], tz, { animate: false, noMoveStart: true });
          }
        } finally {
          syncLock = false;
        }
      };
      intervListEl.appendChild(div);
    });
  }
  document.getElementById("intervCount").textContent = String(totalInterv);

  const winStartSelect = document.getElementById("winStartSelect");
  const winEndSelect = document.getElementById("winEndSelect");
  function populateWindowSelects() {
    const prevS = winStartIdx;
    const prevE = winEndIdx;
    winStartSelect.innerHTML = "";
    winEndSelect.innerHTML = "";
    D.frames.forEach((fr, fi) => {
      const uSec = getFrameUtcSec(fr);
      const lbl = uSec !== null ? formatUtcSec(uSec, false) : fr.dt_str;
      const o1 = document.createElement("option");
      o1.value = String(fi); o1.textContent = lbl;
      winStartSelect.appendChild(o1);
      const o2 = document.createElement("option");
      o2.value = String(fi); o2.textContent = lbl;
      winEndSelect.appendChild(o2);
    });
    winStartSelect.value = String(prevS);
    winEndSelect.value = String(prevE);
  }
  populateWindowSelects();

  function applyWindowBounds() {
    slider.min = String(winStartIdx);
    slider.max = String(winEndIdx);
    winStartSelect.value = String(winStartIdx);
    winEndSelect.value = String(winEndIdx);
    if (curFrame < winStartIdx) setFrame(winStartIdx);
    else if (curFrame > winEndIdx) setFrame(winEndIdx);
    else drawHyeto(curFrame, findNearestFrameIdx(D.frames[curFrame].t_sec + offsetHydH * 3600));
  }
  winStartSelect.onchange = (e) => {
    winStartIdx = parseInt(e.target.value, 10) || 0;
    if (winStartIdx > winEndIdx) winEndIdx = winStartIdx;
    applyWindowBounds();
  };
  winEndSelect.onchange = (e) => {
    winEndIdx = parseInt(e.target.value, 10) || 0;
    if (winEndIdx < winStartIdx) winStartIdx = winEndIdx;
    applyWindowBounds();
  };

  // Frame state & preloading cache
  let curFrame = 0;
  let playing = false;
  let timerId = null;
  let speedMul = 1.0;
  const imgCache = new Map();

  function preloadAround(idx) {
    for (let d = 0; d <= 5; d++) {
      const fi = idx + d;
      if (fi >= D.frames.length) break;
      if (isWebGL) {
        for (const k of tplKeys) {
          const cacheKey = k + "_" + fi;
          if (!glFrameCache.has(cacheKey) && D.webgl.frames[k] && D.webgl.frames[k][fi]) {
            inflateZlibB64(D.webgl.frames[k][fi]).then((arr) => glFrameCache.set(cacheKey, arr));
          }
        }
      } else if (!D.frames_b64) {
        for (const k of tplKeys) {
          const u = frameUrl(k, fi, D.templates[k].dir);
          if (!imgCache.has(u)) {
            const im = new Image();
            im.src = u;
            imgCache.set(u, im);
          }
        }
      }
      if (!D.frames_b64 && activeRainKey !== "none" && D.rain_layers && D.rain_layers[activeRainKey]) {
        const ur = frameUrl(activeRainKey, fi, D.rain_layers[activeRainKey].dir);
        if (!imgCache.has(ur)) {
          const imr = new Image();
          imr.src = ur;
          imgCache.set(ur, imr);
        }
      }
    }
  }

  const slider = document.getElementById("timeSlider");
  slider.min = String(winStartIdx);
  slider.max = String(winEndIdx);

  function updateTemporalMarkers(tSec) {
    for (const k of tplKeys) {
      const m = maps[k];
      for (const item of markerPools[k]) {
        const age = tSec - item.pt.t_sec;
        if (age < 0) {
          if (item.visible) { m.removeLayer(item.marker); item.visible = false; }
          continue;
        }
        if (item.tl.mode === "rouge_puis_vert") {
          const st = age <= item.tl.fenetre_sec ? "red" : "green";
          if (!item.visible) { item.marker.addTo(m); item.visible = true; }
          if (item.state !== st) {
            if (st === "red") {
              item.marker.setStyle({ radius: 7, fillColor: "#e31a1c", weight: 1.5 });
            } else {
              item.marker.setStyle({ radius: 4, fillColor: "#33a02c", weight: 0.9 });
            }
            item.state = st;
          }
        } else {
          if (!item.visible) { item.marker.addTo(m); item.visible = true; }
        }
      }
    }
  }

  function drawHyeto(curIdx, hydIdx) {
    const card = document.getElementById("hyetoCard");
    const H = D.hyeto;
    const hasNet = !!(H && H.net_t_h && H.net_t_h.length);
    const hasRaw = !!(H && H.raw_t_h && H.raw_t_h.length);
    if (!H || (!hasNet && !hasRaw) || !D.frames.length) {
      if (card) card.style.display = "none";
      return;
    }
    if (card) card.style.display = "block";
    if (card && card.classList.contains("collapsed")) return;

    const cvs = document.getElementById("hyetoCanvas");
    const wrap = document.getElementById("hyetoCanvasWrap");
    const rect = wrap ? wrap.getBoundingClientRect() : cvs.getBoundingClientRect();
    const w = Math.max(120, Math.round(rect.width || cvs.clientWidth || 370));
    const h = Math.max(60, Math.round(rect.height || cvs.clientHeight || 128));
    const dpr = Math.min(3, Math.max(window.devicePixelRatio || 1, 2));
    const pxW = Math.round(w * dpr);
    const pxH = Math.round(h * dpr);
    if (cvs.width !== pxW || cvs.height !== pxH) { cvs.width = pxW; cvs.height = pxH; }
    const ctx = cvs.getContext("2d");
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
    ctx.clearRect(0, 0, w, h);
    ctx.fillStyle = "#ffffff";
    ctx.fillRect(0, 0, w, h);

    const pl = 40, pr = 40, pt = 14, pb = 10;
    const pw = Math.max(10, w - pl - pr), ph = Math.max(10, h - pt - pb);
    const maxT = Math.max(1e-3, D.frames[D.frames.length - 1].t_h);
    const maxInt = Math.max(5, ...(H.raw_int || [0]), ...(H.net_int || [0])) * 1.15;
    const maxCum = Math.max(5, ...(H.raw_cum || [0]), ...(H.net_cum || [0])) * 1.15;
    const netLimIdx = (typeof hydIdx === "number" ? hydIdx : curIdx);

    // Subtle shading outside selected start/end window
    if (winStartIdx > 0 || winEndIdx < D.frames.length - 1) {
      const wsX = pl + (D.frames[winStartIdx].t_h / maxT) * pw;
      const weX = pl + (D.frames[winEndIdx].t_h / maxT) * pw;
      ctx.fillStyle = "rgba(15, 23, 42, 0.08)";
      if (wsX > pl) ctx.fillRect(pl, pt, wsX - pl, ph);
      if (weX < pl + pw) ctx.fillRect(weX, pt, (pl + pw) - weX, ph);
    }

    // Horizontal gridlines & Y-axis ticks (no X time ticks)
    const isLarge = !!(card && card.classList.contains("large"));
    const nTicks = isLarge ? 4 : 3;
    ctx.font = (isLarge ? "10.5px" : "9.5px") + " Consolas, monospace";
    ctx.textBaseline = "middle";
    for (let ti = 0; ti <= nTicks; ti++) {
      const frac = ti / nTicks;
      const yy = pt + frac * ph;
      ctx.strokeStyle = ti === 0 || ti === nTicks ? "#cbd5e1" : "#f1f5f9";
      ctx.lineWidth = 1;
      ctx.beginPath(); ctx.moveTo(pl, yy); ctx.lineTo(pl + pw, yy); ctx.stroke();

      // Left Y: inverted intensity (0 at top, maxInt at bottom)
      const intVal = frac * maxInt;
      ctx.fillStyle = "#0369a1";
      ctx.textAlign = "right";
      ctx.fillText(intVal >= 10 ? String(Math.round(intVal)) : intVal.toFixed(1), pl - 4, yy);

      // Right Y: cumulated mm (maxCum at top, 0 at bottom)
      const cumVal = (1.0 - frac) * maxCum;
      ctx.fillStyle = "#6b21a8";
      ctx.textAlign = "left";
      ctx.fillText(cumVal >= 10 ? String(Math.round(cumVal)) : cumVal.toFixed(1), pl + pw + 4, yy);
    }
    ctx.fillStyle = "#0369a1"; ctx.font = "bold " + (isLarge ? "9.5px" : "8.5px") + " sans-serif";
    ctx.textAlign = "left"; ctx.fillText("mm/h", 2, 7);
    ctx.fillStyle = "#6b21a8"; ctx.textAlign = "right"; ctx.fillText("mm", w - 2, 7);

    ctx.strokeStyle = "#cbd5e1"; ctx.lineWidth = 1;
    ctx.strokeRect(pl, pt, pw, ph);

    // Inverted raw bars (#00D8FF)
    if (hasRaw) {
      const bw = Math.max(2, (pw / Math.max(8, H.raw_t_h.length)) * 0.85);
      ctx.fillStyle = "rgba(0, 216, 255, 0.78)";
      for (let i = 0; i < H.raw_t_h.length; i++) {
        if (H.raw_t_h[i] > maxT) continue;
        const x = pl + (H.raw_t_h[i] / maxT) * pw;
        const bh = (H.raw_int[i] / maxInt) * ph;
        ctx.fillRect(x - bw * 0.5, pt, bw, bh);
      }
    }
    // Inverted net bars up to netLimIdx (#A020F0)
    if (hasNet) {
      const bw = Math.max(2, (pw / Math.max(8, H.net_t_h.length)) * 0.85);
      ctx.fillStyle = "rgba(160, 32, 240, 0.82)";
      const lim = Math.min(netLimIdx + 1, H.net_t_h.length);
      for (let i = 0; i < lim; i++) {
        const x = pl + (H.net_t_h[i] / maxT) * pw;
        const bh = (H.net_int[i] / maxInt) * ph;
        ctx.fillRect(x - bw * 0.5, pt, bw, bh);
      }
    }
    // Cumulated raw curve
    if (hasRaw && H.raw_cum) {
      ctx.strokeStyle = "#0099CC"; ctx.lineWidth = 1.5; ctx.beginPath();
      let started = false;
      for (let i = 0; i < H.raw_t_h.length; i++) {
        if (H.raw_t_h[i] > maxT) continue;
        const x = pl + (H.raw_t_h[i] / maxT) * pw;
        const y = pt + ph - (H.raw_cum[i] / maxCum) * ph;
        if (!started) { ctx.moveTo(x, y); started = true; } else ctx.lineTo(x, y);
      }
      ctx.stroke();
    }
    // Cumulated net curve up to netLimIdx
    if (hasNet && H.net_cum) {
      ctx.strokeStyle = "#7A1FA2"; ctx.lineWidth = 1.8; ctx.beginPath();
      const lim = Math.min(netLimIdx + 1, H.net_t_h.length);
      for (let i = 0; i < lim; i++) {
        const x = pl + (H.net_t_h[i] / maxT) * pw;
        const y = pt + ph - (H.net_cum[i] / maxCum) * ph;
        if (i === 0) ctx.moveTo(x, y); else ctx.lineTo(x, y);
      }
      ctx.stroke();
    }
    // Live red cursor
    const cx = pl + (D.frames[curIdx].t_h / maxT) * pw;
    ctx.strokeStyle = "#e31a1c"; ctx.lineWidth = 1.8;
    ctx.beginPath(); ctx.moveTo(cx, pt); ctx.lineTo(cx, pt + ph); ctx.stroke();
  }

  function updateEffectiveTimesDisplay(fr, hydIdx, rainIdx, obsSec) {
    const baseUtc = getFrameUtcSec(fr);
    const effHydEl = document.getElementById("effHydDt");
    const effRainEl = document.getElementById("effRainDt");
    const effRadarEl = document.getElementById("effRadarDt");
    const effGaugesEl = document.getElementById("effGaugesDt");
    const effObsEl = document.getElementById("effObsDt");
    const hydFr = D.frames[hydIdx] || fr;
    const rainFr = D.frames[rainIdx] || fr;
    if (effHydEl) {
      const hUtc = getFrameUtcSec(hydFr);
      effHydEl.textContent = "Effectif : " + (hUtc !== null ? formatUtcSec(hUtc, true) : hydFr.dt_str) +
        " (pas " + (hydIdx + 1) + ")";
    }
    if (effRainEl) {
      const rUtc = getFrameUtcSec(rainFr);
      effRainEl.textContent = "Effectif : " + (rUtc !== null ? formatUtcSec(rUtc, true) : rainFr.dt_str) +
        " (pas " + (rainIdx + 1) + ")";
    }
    if (effRadarEl) {
      if (hasRadarExt) {
        const targetUtc = (baseUtc !== null ? baseUtc : 0) + offsetRadarH * 3600;
        const radMatch = findNearestTimeEntry(D.radar_ext.frames, targetUtc, "t_utc_sec", 7200);
        effRadarEl.textContent = radMatch
          ? ("Effectif : " + formatUtcSec(radMatch.item.t_utc_sec, true) + " (radar " + (radMatch.idx + 1) + ")")
          : "Effectif : hors fenetre radar";
      } else {
        effRadarEl.textContent = "Effectif : non charge";
      }
    }
    if (effGaugesEl) {
      if (hasGauges) {
        const gUtc = baseUtc !== null ? baseUtc + offsetGaugesH * 3600 : null;
        const gMatch = gUtc !== null ? findNearestTimeEntry(D.gauges.records, gUtc, "t_utc_sec", 3600) : null;
        effGaugesEl.textContent = gMatch
          ? ("Effectif : " + formatUtcSec(gMatch.item.t_utc_sec, true))
          : (gUtc !== null ? ("Effectif : " + formatUtcSec(gUtc, true) + " (hors fenetre)") : "--");
      } else {
        effGaugesEl.textContent = "Effectif : non charge";
      }
    }
    if (effObsEl) {
      const oUtc = baseUtc !== null ? baseUtc + offsetObsH * 3600 : null;
      effObsEl.textContent = "Effectif : " + (oUtc !== null ? formatUtcSec(oUtc, true) : ("t = " + (obsSec / 3600).toFixed(2) + " h"));
    }
  }

  function updateGaugeMarkers(obsUtcSec, reuseLastRecord) {
    if (!hasGauges) return;
    let rec = null;
    if (!reuseLastRecord) {
      const match = (obsUtcSec !== null && isFinite(obsUtcSec))
        ? findNearestTimeEntry(D.gauges.records, obsUtcSec, "t_utc_sec", 3600)
        : null;
      currentGaugeRecordSec = match ? match.item.t_utc_sec : null;
      currentGaugeValues = match ? (match.item.values || {}) : {};
    }
    for (const k of tplKeys) {
      const m = maps[k];
      if (!m) continue;
      const showLabel = m.getZoom() >= 10;
      for (const item of (gaugeMarkerPools[k] || [])) {
        const st = item.station;
        const wantVisible = showGauges && enabledGaugeSources.has(st.source);
        if (!wantVisible) {
          if (item.visible) { m.removeLayer(item.marker); item.visible = false; }
          continue;
        }
        if (!item.visible) { item.marker.addTo(m); item.visible = true; }
        const val = Object.prototype.hasOwnProperty.call(currentGaugeValues, st.id) ? currentGaugeValues[st.id] : null;
        const keyStr = (val === null || val === undefined ? "null" : val.toFixed(2)) + "|" + (showLabel ? "1" : "0");
        if (item.lastKey !== keyStr) {
          item.marker.setIcon(makeGaugeDivIcon(st, val, showLabel));
          item.lastKey = keyStr;
        }
      }
    }
  }

  async function setFrame(idx) {
    if (!D.frames.length) return;
    curFrame = Math.max(winStartIdx, Math.min(idx, winEndIdx));
    const fr = D.frames[curFrame];
    const tRefSec = fr.t_sec;
    const hydIdx = offsetHydH === 0 ? curFrame : findNearestFrameIdx(tRefSec + offsetHydH * 3600);
    const rainIdx = offsetRainH === 0 ? curFrame : findNearestFrameIdx(tRefSec + offsetRainH * 3600);
    const obsTSec = tRefSec + offsetObsH * 3600;

    slider.value = String(curFrame);
    const refUtc = getFrameUtcSec(fr);
    document.getElementById("timeDisplay").textContent = refUtc !== null ? formatUtcSec(refUtc, true) : fr.dt_str;
    document.getElementById("frameCounter").textContent = "Pas " + (curFrame + 1) + " / " + D.frames.length;
    document.getElementById("hourCounter").textContent = "t = " + fr.t_h.toFixed(2) + " h";
    updateEffectiveTimesDisplay(fr, hydIdx, rainIdx, obsTSec);

    for (const k of tplKeys) {
      if (isWebGL && glReady && glState[k]) {
        const cacheKey = k + "_" + hydIdx;
        let arr = glFrameCache.get(cacheKey);
        if (!arr && D.webgl.frames[k] && D.webgl.frames[k][hydIdx]) {
          arr = await inflateZlibB64(D.webgl.frames[k][hydIdx]);
          glFrameCache.set(cacheKey, arr);
        }
        if (arr) {
          const st = glState[k];
          st.gl.bindBuffer(st.gl.ARRAY_BUFFER, st.valBuf);
          st.gl.bufferSubData(st.gl.ARRAY_BUFFER, 0, arr);
          drawWebGL(k);
        }
      } else if (!isWebGL) {
        const url = frameUrl(k, hydIdx, D.templates[k].dir);
        const act = ovActive[k];
        const stby = ovStandby[k];
        if (stby) {
          stby.setUrl(url);
          stby.setOpacity(currentOpacity);
          if (act) act.setOpacity(0);
          ovActive[k] = stby;
          ovStandby[k] = act;
        } else if (act) {
          act.setUrl(url);
        }
      }

      const rMeta = rainLayerMetaFor(activeRainKey);
      const showRainOnK = (
        activeRainKey !== "none" && rMeta &&
        (rainTarget === "both" || rainTarget === k)
      );
      let rUrl = "";
      if (activeRainKey === "RADAR_EXT" && hasRadarExt) {
        const targetUtc = (refUtc !== null ? refUtc : (D.t0_utc_sec || 0) + tRefSec) + offsetRadarH * 3600;
        const radMatch = findNearestTimeEntry(D.radar_ext.frames, targetUtc, "t_utc_sec", 7200);
        if (radMatch) {
          rUrl = (D.frames_b64 && D.frames_b64["RADAR_EXT"])
            ? (D.frames_b64["RADAR_EXT"][radMatch.idx] || "")
            : radMatch.item.file;
        }
      } else if (activeRainKey !== "none" && rMeta) {
        rUrl = frameUrl(activeRainKey, rainIdx, rMeta.dir);
      }

      if (showRainOnK && rUrl) {
        const rAct = rainActive[k];
        const rStby = rainStandby[k];
        if (rStby) {
          rStby.setUrl(rUrl);
          rStby.setOpacity(rainOpacity);
          if (rAct) rAct.setOpacity(0);
          rainActive[k] = rStby;
          rainStandby[k] = rAct;
        }
      } else {
        if (rainActive[k]) rainActive[k].setOpacity(0);
        if (rainStandby[k]) rainStandby[k].setOpacity(0);
      }
    }
    if (activeRainKey !== "none" && rainTarget === "mini") {
      if (activeRainKey === "RADAR_EXT" && hasRadarExt) {
        const targetUtc = (refUtc !== null ? refUtc : (D.t0_utc_sec || 0) + tRefSec) + offsetRadarH * 3600;
        const radMatch = findNearestTimeEntry(D.radar_ext.frames, targetUtc, "t_utc_sec", 7200);
        rainMiniImg.src = radMatch
          ? ((D.frames_b64 && D.frames_b64["RADAR_EXT"]) ? (D.frames_b64["RADAR_EXT"][radMatch.idx] || "") : radMatch.item.file)
          : "";
      } else if (D.rain_layers && D.rain_layers[activeRainKey]) {
        rainMiniImg.src = frameUrl(activeRainKey, rainIdx, D.rain_layers[activeRainKey].dir);
      }
    }
    updateTemporalMarkers(obsTSec);
    const gaugeUtcSec = refUtc !== null ? (refUtc + offsetGaugesH * 3600) : ((D.t0_utc_sec || 0) + tRefSec + offsetGaugesH * 3600);
    updateGaugeMarkers(gaugeUtcSec, false);
    drawHyeto(curFrame, hydIdx);
    preloadAround(hydIdx);
    scheduleSaveState();
  }

  function startTimer() {
    stopTimer();
    const intervalMs = Math.max(40, Math.round(1000 / ((D.fps_defaut || 5) * speedMul)));
    timerId = setInterval(() => {
      const nxt = curFrame + 1 <= winEndIdx ? curFrame + 1 : winStartIdx;
      setFrame(nxt);
    }, intervalMs);
  }
  function stopTimer() {
    if (timerId !== null) { clearInterval(timerId); timerId = null; }
  }
  function togglePlay() {
    playing = !playing;
    document.getElementById("btnPlay").innerHTML = playing ? "&#10074;&#10074;" : "&#9654;";
    if (playing) startTimer();
    else {
      stopTimer();
      scheduleSaveState(150);
    }
  }

  document.getElementById("btnPlay").onclick = togglePlay;
  document.getElementById("btnFirst").onclick = () => setFrame(winStartIdx);
  document.getElementById("btnLast").onclick = () => setFrame(winEndIdx);
  document.getElementById("btnPrev").onclick = () => setFrame(curFrame - 1);
  document.getElementById("btnNext").onclick = () => setFrame(curFrame + 1);
  slider.oninput = () => setFrame(parseInt(slider.value, 10));

  document.getElementById("speedSelect").onchange = (e) => {
    speedMul = parseFloat(e.target.value) || 1.0;
    if (playing) startTimer();
  };

  document.getElementById("opacitySlider").oninput = (e) => {
    currentOpacity = parseInt(e.target.value, 10) / 100.0;
    document.getElementById("opacityVal").textContent = e.target.value + "%";
    for (const k of tplKeys) {
      if (isWebGL) drawWebGL(k);
      else if (ovActive[k]) ovActive[k].setOpacity(currentOpacity);
    }
  };

  document.getElementById("basemapSelect").onchange = (e) => {
    const val = e.target.value;
    for (const k of tplKeys) {
      const m = maps[k];
      if (baseLayers[k]) m.removeLayer(baseLayers[k]);
      const nl = makeTileLayer(val);
      if (nl) nl.addTo(m);
      baseLayers[k] = nl;
    }
  };

  const btnBW = document.getElementById("btnBasemapBW");
  btnBW.onclick = () => {
    basemapBW = !basemapBW;
    btnBW.classList.toggle("active", basemapBW);
    for (const k of tplKeys) {
      const pane = document.getElementById("pane_" + k);
      if (pane) pane.classList.toggle("basemap-bw", basemapBW);
    }
  };

  document.getElementById("basemapOpacitySlider").oninput = (e) => {
    basemapOpacity = parseInt(e.target.value, 10) / 100.0;
    document.getElementById("basemapOpacityVal").textContent = e.target.value + "%";
    for (const k of tplKeys) {
      if (baseLayers[k]) baseLayers[k].setOpacity(basemapOpacity);
    }
  };

  const btnMesh = document.getElementById("btnToggleMesh");
  btnMesh.onclick = () => {
    showMesh = !showMesh;
    btnMesh.classList.toggle("active", showMesh);
    if (isWebGL) tplKeys.forEach((k) => drawWebGL(k));
  };

  document.getElementById("meshOpacitySlider").oninput = (e) => {
    meshOpacity = parseInt(e.target.value, 10) / 100.0;
    document.getElementById("meshOpacityVal").textContent = e.target.value + "%";
    if (isWebGL && showMesh) tplKeys.forEach((k) => drawWebGL(k));
  };

  function refreshRainPlacement() {
    const rInfo = rainLayerMetaFor(activeRainKey);
    const hasLayer = (activeRainKey !== "none" && !!rInfo);
    const rbArr = rainLayerBoundsFor(activeRainKey);
    const rbLeaflet = L.latLngBounds(rbArr[0], rbArr[1]);
    tplKeys.forEach((k) => {
      if (rainActive[k]) rainActive[k].setBounds(rbLeaflet);
      if (rainStandby[k]) rainStandby[k].setBounds(rbLeaflet);
    });
    if (!hasLayer) {
      rainMiniCard.style.display = "none";
      for (const k of tplKeys) {
        const legEl = document.getElementById("rainLegend_" + k);
        if (legEl) legEl.style.display = "none";
      }
      return;
    }
    if (rainTarget === "mini") {
      updateMiniBoxGeometry(rbArr);
      rainMiniTitle.textContent = rInfo.title || activeRainKey;
      let lh = "";
      for (const item of (rInfo.legend || [])) {
        lh += '<div class="leg-row"><span class="leg-swatch" style="background:' + item.color + '"></span><span>' + item.label + '</span></div>';
      }
      rainMiniLegend.innerHTML = lh;
      rainMiniCard.style.display = "flex";
      for (const k of tplKeys) {
        const legEl = document.getElementById("rainLegend_" + k);
        if (legEl) legEl.style.display = "none";
      }
    } else {
      rainMiniCard.style.display = "none";
      for (const k of tplKeys) {
        const legEl = document.getElementById("rainLegend_" + k);
        if (!legEl) continue;
        if (rainTarget === "both" || rainTarget === k) {
          legEl.innerHTML = makeLegendHtml(rInfo, false);
          legEl.style.display = "block";
        } else {
          legEl.style.display = "none";
        }
      }
    }
  }

  function refreshGaugeLegendUI() {
    tplKeys.forEach((k) => {
      const gl = document.getElementById("gaugeLegend_" + k);
      if (!gl) return;
      if (hasGauges && showGauges) {
        gl.innerHTML = makeGaugeLegendHtml(D.gauges);
        gl.style.display = "block";
      } else {
        gl.style.display = "none";
      }
    });
  }

  if (hasGauges) {
    document.getElementById("gaugesControlsGroup").style.display = "inline-flex";
    document.getElementById("gaugesCount").textContent = String(D.gauges.stations.length);
    const btnToggleGauges = document.getElementById("btnToggleGauges");
    const srcWrap = document.getElementById("gaugeSourceBtns");
    const uniqSrcs = Array.from(new Set(D.gauges.stations.map((s) => s.source)));
    uniqSrcs.forEach((sc) => {
      const b = document.createElement("button");
      b.className = "tb-btn active";
      b.textContent = sc;
      b.title = "Afficher/masquer la source " + sc;
      b.onclick = () => {
        if (enabledGaugeSources.has(sc)) enabledGaugeSources.delete(sc);
        else enabledGaugeSources.add(sc);
        b.classList.toggle("active", enabledGaugeSources.has(sc));
        updateGaugeMarkers(currentGaugeRecordSec, true);
      };
      srcWrap.appendChild(b);
    });
    btnToggleGauges.onclick = () => {
      showGauges = !showGauges;
      btnToggleGauges.classList.toggle("active", showGauges);
      refreshGaugeLegendUI();
      updateGaugeMarkers(currentGaugeRecordSec, true);
    };
    refreshGaugeLegendUI();
  }

  document.getElementById("rainOpacitySlider").oninput = (e) => {
    rainOpacity = parseInt(e.target.value, 10) / 100.0;
    document.getElementById("rainOpacityVal").textContent = e.target.value + "%";
    for (const k of tplKeys) {
      const rAct = rainActive[k];
      if (rAct && activeRainKey !== "none" && (rainTarget === "both" || rainTarget === k)) {
        rAct.setOpacity(rainOpacity);
      }
    }
  };

  rainSelect.onchange = (e) => {
    activeRainKey = e.target.value;
    refreshRainPlacement();
    setFrame(curFrame);
  };
  rainTargetSelect.onchange = (e) => {
    rainTarget = e.target.value;
    refreshRainPlacement();
    setFrame(curFrame);
  };

  document.querySelectorAll("[data-view]").forEach((btn) => {
    btn.onclick = () => {
      const prevVisKey = getVisibleKeys()[0] || tplKeys[0];
      document.querySelectorAll("[data-view]").forEach((b) => b.classList.remove("active"));
      btn.classList.add("active");
      const v = btn.getAttribute("data-view");
      tplKeys.forEach((k) => {
        const pane = document.getElementById("pane_" + k);
        if (v === "both" || v === k) pane.classList.remove("hidden");
        else pane.classList.add("hidden");
      });
      setTimeout(() => {
        syncLock = true;
        try {
          tplKeys.forEach((k) => maps[k].invalidateSize());
        } finally {
          syncLock = false;
        }
        const visKey = (v === "both" ? prevVisKey : v);
        syncFrom(visKey);
        if (isWebGL) getVisibleKeys().forEach((k) => drawWebGL(k));
      }, 60);
    };
  });

  document.getElementById("btnFitZoom").onclick = () => {
    const visKeys = getVisibleKeys();
    const refKey = visKeys[0] || tplKeys[0];
    if (!refKey || !maps[refKey]) return;
    syncLock = true;
    try {
      visKeys.forEach((k) => maps[k].invalidateSize({ animate: false }));
      maps[refKey].fitBounds(mapBounds, { animate: false, padding: [18, 18] });
      const c = maps[refKey].getCenter();
      const z = maps[refKey].getZoom();
      tplKeys.forEach((k) => {
        if (k !== refKey && maps[k]) {
          maps[k].setView(c, z, { animate: false, noMoveStart: true });
        }
      });
    } finally {
      syncLock = false;
    }
    if (isWebGL) visKeys.forEach((k) => drawWebGL(k));
  };

  const drawer = document.getElementById("intervDrawer");
  document.getElementById("btnToggleInterv").onclick = () => {
    drawer.classList.toggle("collapsed");
    setTimeout(() => {
      tplKeys.forEach((k) => maps[k].invalidateSize());
      if (isWebGL) tplKeys.forEach((k) => drawWebGL(k));
    }, 60);
  };
  document.getElementById("btnCloseInterv").onclick = () => {
    drawer.classList.add("collapsed");
    setTimeout(() => {
      tplKeys.forEach((k) => maps[k].invalidateSize());
      if (isWebGL) tplKeys.forEach((k) => drawWebGL(k));
    }, 60);
  };

  document.getElementById("hyetoCanvas").onclick = (e) => {
    if (!D.frames.length) return;
    const rect = e.target.getBoundingClientRect();
    const pl = 40, pr = 40, pw = Math.max(1, rect.width - pl - pr);
    const ratio = Math.max(0, Math.min(1, (e.clientX - rect.left - pl) / pw));
    const maxT = D.frames[D.frames.length - 1].t_h;
    const targetH = ratio * maxT;
    let best = winStartIdx, bestDiff = Infinity;
    for (let fi = winStartIdx; fi <= winEndIdx; fi++) {
      const df = Math.abs(D.frames[fi].t_h - targetH);
      if (df < bestDiff) { bestDiff = df; best = fi; }
    }
    setFrame(best);
  };

  // Rain miniature resize & collapse
  document.getElementById("btnRainMiniSize").onclick = () => {
    rainMiniCard.classList.toggle("large");
    updateMiniBoxGeometry(rainLayerBoundsFor(activeRainKey));
  };
  document.getElementById("btnRainMiniToggle").onclick = () => {
    const collapsed = rainMiniCard.classList.toggle("collapsed");
    document.getElementById("btnRainMiniToggle").innerHTML = collapsed ? "+" : "&minus;";
    if (!collapsed) updateMiniBoxGeometry(rainLayerBoundsFor(activeRainKey));
  };

  // Hyetograph resize & collapse
  const hyetoCard = document.getElementById("hyetoCard");
  document.getElementById("btnHyetoSize").onclick = () => {
    hyetoCard.classList.toggle("large");
    requestAnimationFrame(() => {
      drawHyeto(curFrame, findNearestFrameIdx(D.frames[curFrame].t_sec + offsetHydH * 3600));
    });
  };
  document.getElementById("btnHyetoToggle").onclick = () => {
    const collapsed = hyetoCard.classList.toggle("collapsed");
    document.getElementById("btnHyetoToggle").innerHTML = collapsed ? "+" : "&minus;";
    if (!collapsed) {
      requestAnimationFrame(() => {
        drawHyeto(curFrame, findNearestFrameIdx(D.frames[curFrame].t_sec + offsetHydH * 3600));
      });
    }
  };

  // UTC <-> Europe/Paris toggle
  const btnTzMode = document.getElementById("btnTzMode");
  btnTzMode.onclick = () => {
    tzMode = tzMode === "utc" ? "paris" : "utc";
    btnTzMode.textContent = tzMode === "utc" ? "Heure: UTC" : "Heure: Paris";
    btnTzMode.classList.toggle("active", tzMode === "paris");
    populateWindowSelects();
    for (const row of intervRows) {
      const uSec = getPointUtcSec(row.pt);
      row.el.textContent = uSec !== null ? formatUtcSec(uSec, false) : row.pt.dt_str;
    }
    setFrame(curFrame);
  };

  // Ctrl fine zoom badge
  const ctrlBadge = document.getElementById("ctrlZoomBadge");
  window.addEventListener("keydown", (e) => {
    if (e.key === "Control" || e.ctrlKey) ctrlBadge.classList.add("active");
    if (e.code === "Space" && !e.target.matches("input,select,textarea")) { e.preventDefault(); togglePlay(); }
    else if (e.code === "ArrowRight" && !e.target.matches("input,select")) setFrame(curFrame + 1);
    else if (e.code === "ArrowLeft" && !e.target.matches("input,select")) setFrame(curFrame - 1);
  });
  window.addEventListener("keyup", (e) => {
    if (!e.ctrlKey) ctrlBadge.classList.remove("active");
  });
  window.addEventListener("blur", () => ctrlBadge.classList.remove("active"));

  // Independent layer offsets panel
  const offsetsPanel = document.getElementById("offsetsPanel");
  const videoExportPanel = document.getElementById("videoExportPanel");
  const offsetHydInput = document.getElementById("offsetHydInput");
  const offsetRainInput = document.getElementById("offsetRainInput");
  const offsetRadarInput = document.getElementById("offsetRadarInput");
  const offsetGaugesInput = document.getElementById("offsetGaugesInput");
  const offsetObsInput = document.getElementById("offsetObsInput");
  document.getElementById("btnToggleOffsets").onclick = () => {
    videoExportPanel.classList.remove("open");
    offsetsPanel.classList.toggle("open");
  };
  document.getElementById("btnCloseOffsets").onclick = () => offsetsPanel.classList.remove("open");

  function syncOffsetsFromInputs() {
    offsetHydH = Math.max(-12, Math.min(12, parseFloat(offsetHydInput.value) || 0));
    offsetRainH = Math.max(-12, Math.min(12, parseFloat(offsetRainInput.value) || 0));
    offsetRadarH = Math.max(-12, Math.min(12, parseFloat(offsetRadarInput.value) || 0));
    offsetGaugesH = Math.max(-12, Math.min(12, parseFloat(offsetGaugesInput.value) || 0));
    offsetObsH = Math.max(-12, Math.min(12, parseFloat(offsetObsInput.value) || 0));
    const anyActive = (offsetHydH !== 0 || offsetRainH !== 0 || offsetRadarH !== 0 || offsetGaugesH !== 0 || offsetObsH !== 0);
    document.getElementById("btnToggleOffsets").classList.toggle("active", anyActive);
    setFrame(curFrame);
  }
  offsetHydInput.oninput = syncOffsetsFromInputs;
  offsetRainInput.oninput = syncOffsetsFromInputs;
  offsetRadarInput.oninput = syncOffsetsFromInputs;
  offsetGaugesInput.oninput = syncOffsetsFromInputs;
  offsetObsInput.oninput = syncOffsetsFromInputs;
  document.querySelectorAll("[data-reset-offset]").forEach((btn) => {
    btn.onclick = () => {
      const k = btn.getAttribute("data-reset-offset");
      if (k === "hyd") offsetHydInput.value = "0";
      else if (k === "rain") offsetRainInput.value = "0";
      else if (k === "radar") offsetRadarInput.value = "0";
      else if (k === "gauges") offsetGaugesInput.value = "0";
      else if (k === "obs") offsetObsInput.value = "0";
      syncOffsetsFromInputs();
    };
  });
  document.getElementById("btnResetAllOffsets").onclick = () => {
    offsetHydInput.value = "0";
    offsetRainInput.value = "0";
    offsetRadarInput.value = "0";
    offsetGaugesInput.value = "0";
    offsetObsInput.value = "0";
    syncOffsetsFromInputs();
  };

  // In-browser canvas + MediaRecorder video export
  document.getElementById("btnExportVideo").onclick = () => {
    offsetsPanel.classList.remove("open");
    videoExportPanel.classList.toggle("open");
  };
  document.getElementById("btnCloseVideoExport").onclick = () => {
    if (!videoExportRunning) videoExportPanel.classList.remove("open");
  };
  document.getElementById("btnCancelVideoExport").onclick = () => {
    videoExportCancel = true;
  };

  function waitMs(ms) { return new Promise((res) => setTimeout(res, ms)); }
  function nextAnimFrame() { return new Promise((res) => requestAnimationFrame(() => res())); }

  function drawLegendCardCanvas(ctx, x, y, titleTxt, legendItems, temporalLayers) {
    const lineH = 14, pad = 8;
    const rows = (legendItems || []).slice(0, 14);
    const tlCount = (temporalLayers || []).length;
    const boxW = 178;
    const boxH = pad * 2 + 16 + (rows.length + tlCount) * lineH;
    ctx.save();
    ctx.fillStyle = "rgba(255,255,255,0.93)";
    ctx.strokeStyle = "#cbd5e1";
    ctx.lineWidth = 1;
    ctx.fillRect(x, y, boxW, boxH);
    ctx.strokeRect(x, y, boxW, boxH);
    ctx.fillStyle = "#0f172a";
    ctx.font = "bold 10.5px sans-serif";
    ctx.textAlign = "left"; ctx.textBaseline = "top";
    ctx.fillText(String(titleTxt || "").slice(0, 26), x + pad, y + pad);
    let cy = y + pad + 16;
    ctx.font = "10px sans-serif";
    for (const item of rows) {
      ctx.fillStyle = item.color;
      ctx.fillRect(x + pad, cy + 2, 12, 9);
      ctx.strokeStyle = "#555"; ctx.strokeRect(x + pad, cy + 2, 12, 9);
      ctx.fillStyle = "#0f172a";
      ctx.fillText(String(item.label || "").slice(0, 22), x + pad + 17, cy);
      cy += lineH;
    }
    for (const tl of (temporalLayers || [])) {
      ctx.fillStyle = "#e31a1c"; ctx.beginPath(); ctx.arc(x + pad + 5, cy + 6, 4, 0, Math.PI * 2); ctx.fill();
      if (tl.mode === "rouge_puis_vert") {
        ctx.fillStyle = "#33a02c"; ctx.beginPath(); ctx.arc(x + pad + 14, cy + 6, 3, 0, Math.PI * 2); ctx.fill();
      }
      ctx.fillStyle = "#0f172a";
      ctx.fillText(String(tl.nom || "").slice(0, 20), x + pad + 21, cy);
      cy += lineH;
    }
    ctx.restore();
  }

  const cleanSrcCache = new Map();
  function isImageOriginClean(img) {
    if (!img || !img.complete || img.naturalWidth <= 0) return false;
    const src = img.currentSrc || img.src || "";
    if (!src) return false;
    if (src.startsWith("data:") || src.startsWith("blob:")) return true;
    if (cleanSrcCache.has(src)) return cleanSrcCache.get(src);
    let clean = false;
    try {
      const pc = document.createElement("canvas");
      pc.width = 1; pc.height = 1;
      const pctx = pc.getContext("2d");
      pctx.drawImage(img, 0, 0, 1, 1);
      pctx.getImageData(0, 0, 1, 1);
      clean = true;
    } catch (e) {
      clean = false;
    }
    cleanSrcCache.set(src, clean);
    return clean;
  }

  function composeDashboardToCanvas(compCvs) {
    const ctx = compCvs.getContext("2d");
    const wsEl = document.querySelector(".workspace");
    const wsRect = wsEl.getBoundingClientRect();
    const logW = Math.max(1, wsRect.width);
    const topH = 56;
    const logH = topH + Math.max(1, wsRect.height);
    const uiScale = compCvs.width / logW;

    ctx.save();
    ctx.setTransform(1, 0, 0, 1, 0, 0);
    ctx.fillStyle = "#ffffff";
    ctx.fillRect(0, 0, compCvs.width, compCvs.height);
    ctx.scale(uiScale, uiScale);
    ctx.imageSmoothingEnabled = true;
    ctx.imageSmoothingQuality = "high";

    // Top banner
    ctx.fillStyle = "#ffffff";
    ctx.fillRect(0, 0, logW, topH);
    ctx.strokeStyle = "#cbd5e1"; ctx.lineWidth = 2;
    ctx.beginPath(); ctx.moveTo(0, topH); ctx.lineTo(logW, topH); ctx.stroke();

    const maxPrimaryW = logW * 0.34;
    const primaryLogoImg = document.querySelector("#logoWrap img");
    if (primaryLogoImg && isImageOriginClean(primaryLogoImg) && primaryLogoImg.naturalHeight > 0) {
      const ar = primaryLogoImg.naturalWidth / primaryLogoImg.naturalHeight;
      let lh = topH - 6;
      let lw = lh * ar;
      if (lw > maxPrimaryW) {
        lw = maxPrimaryW;
        lh = lw / ar;
      }
      const ly = Math.round((topH - lh) * 0.5);
      try { ctx.drawImage(primaryLogoImg, 14, ly, lw, lh); } catch (e) {}
    }

    const titleLines = String(D.titre_evt || "Cartino2D").split("\\n").slice(0, 3);
    ctx.fillStyle = "#0f172a"; ctx.font = "bold 13px sans-serif";
    ctx.textAlign = "center"; ctx.textBaseline = "middle";
    titleLines.forEach((ln, li) => {
      const yPos = topH * 0.5 + (li - (titleLines.length - 1) * 0.5) * 16;
      ctx.fillText(ln, logW * 0.5, yPos);
    });

    const rightItems = [];
    const maxRightSpan = logW * 0.36;
    const logoGap = 12;
    let totalRightW = 0;
    document.querySelectorAll("#logoWrapRight img").forEach((logoImg) => {
      if (!isImageOriginClean(logoImg) || !logoImg.naturalHeight) return;
      const sz = computeEqualAreaLogoSize(logoImg.naturalWidth, logoImg.naturalHeight);
      const nextW = totalRightW + (rightItems.length ? logoGap : 0) + sz.w;
      if (rightItems.length > 0 && nextW > maxRightSpan) return;
      rightItems.push({ img: logoImg, w: sz.w, h: sz.h });
      totalRightW = nextW;
    });
    let curRightX = logW - 14 - totalRightW;
    for (const item of rightItems) {
      const ly = Math.round((topH - item.h) * 0.5);
      try { ctx.drawImage(item.img, curRightX, ly, item.w, item.h); } catch (e) {}
      curRightX += item.w + logoGap;
    }

    // Map panes in logical workspace coordinates
    const visKeys = getVisibleKeys();
    for (const k of visKeys) {
      const paneEl = document.getElementById("pane_" + k);
      const mapEl = document.getElementById("map_" + k);
      const pr = paneEl.getBoundingClientRect();
      const px = pr.left - wsRect.left;
      const py = topH + (pr.top - wsRect.top);
      const pw = pr.width;
      const ph = pr.height;

      ctx.save();
      ctx.beginPath(); ctx.rect(px, py, pw, ph); ctx.clip();
      ctx.fillStyle = "#f8fafc"; ctx.fillRect(px, py, pw, ph);

      // Tiles
      const mr = mapEl.getBoundingClientRect();
      const tiles = mapEl.querySelectorAll("img.leaflet-tile-loaded");
      ctx.globalAlpha = basemapOpacity;
      ctx.filter = basemapBW ? "grayscale(100%) brightness(108%) contrast(92%)" : "none";
      tiles.forEach((tile) => {
        if (!isImageOriginClean(tile)) return;
        const tr = tile.getBoundingClientRect();
        try {
          ctx.drawImage(tile, px + (tr.left - mr.left), py + (tr.top - mr.top), tr.width, tr.height);
        } catch (e) {}
      });
      ctx.filter = "none"; ctx.globalAlpha = 1.0;

      // Rain overlay if rendered on this map
      const rAct = rainActive[k];
      if (rAct && rAct._image && rAct._image.style.opacity !== "0" && isImageOriginClean(rAct._image)) {
        const rr = rAct._image.getBoundingClientRect();
        ctx.globalAlpha = parseFloat(rAct._image.style.opacity) || rainOpacity;
        try { ctx.drawImage(rAct._image, px + (rr.left - mr.left), py + (rr.top - mr.top), rr.width, rr.height); } catch (e) {}
        ctx.globalAlpha = 1.0;
      }

      // Hydraulic layer (WebGL canvas or PNG overlay)
      if (isWebGL && glState[k] && glState[k].cvs) {
        try { ctx.drawImage(glState[k].cvs, px, py, pw, ph); } catch (e) {}
      } else if (!isWebGL && ovActive[k] && ovActive[k]._image && isImageOriginClean(ovActive[k]._image)) {
        const or = ovActive[k]._image.getBoundingClientRect();
        ctx.globalAlpha = currentOpacity;
        try { ctx.drawImage(ovActive[k]._image, px + (or.left - mr.left), py + (or.top - mr.top), or.width, or.height); } catch (e) {}
        ctx.globalAlpha = 1.0;
      }

      // Basin contours projected
      ctx.strokeStyle = "#111827"; ctx.lineWidth = 1.8;
      for (const ring of (D.valid_zone_rings || [])) {
        if (!ring.length) continue;
        ctx.beginPath();
        ring.forEach((pt, ri) => {
          const cpt = maps[k].latLngToContainerPoint(pt);
          const cx = px + cpt.x, cy = py + cpt.y;
          if (ri === 0) ctx.moveTo(cx, cy); else ctx.lineTo(cx, cy);
        });
        ctx.closePath(); ctx.stroke();
      }

      // Visible temporal points
      for (const item of (markerPools[k] || [])) {
        if (!item.visible) continue;
        const cpt = maps[k].latLngToContainerPoint([item.pt.lat, item.pt.lon]);
        const mx = px + cpt.x, my = py + cpt.y;
        const isGreen = item.state === "green";
        ctx.fillStyle = isGreen ? "#33a02c" : "#e31a1c";
        ctx.strokeStyle = "#ffffff"; ctx.lineWidth = isGreen ? 1.0 : 1.5;
        ctx.beginPath(); ctx.arc(mx, my, isGreen ? 4 : 6.5, 0, Math.PI * 2); ctx.fill(); ctx.stroke();
      }

      // Visible rain gauges
      if (hasGauges && showGauges) {
        const showGLabel = maps[k].getZoom() >= 10;
        for (const item of (gaugeMarkerPools[k] || [])) {
          if (!item.visible) continue;
          const st = item.station;
          const cpt = maps[k].latLngToContainerPoint([st.lat, st.lon]);
          const gx = px + cpt.x, gy = py + cpt.y;
          const val = Object.prototype.hasOwnProperty.call(currentGaugeValues, st.id) ? currentGaugeValues[st.id] : null;
          const isNull = (val === null || val === undefined || !isFinite(val));
          const col = getRainColorForVal(val, D.gauges);
          const scLow = String(st.source || "").toLowerCase();
          const bCol = scLow === "edf" ? "#1e3a8a" : (scLow === "netatmo" ? "#475569" : (scLow === "static" ? "#166534" : "#111827"));
          ctx.fillStyle = col;
          ctx.strokeStyle = bCol; ctx.lineWidth = 1.8;
          if (scLow === "edf") {
            ctx.fillRect(gx - 5.5, gy - 5.5, 11, 11);
            ctx.strokeRect(gx - 5.5, gy - 5.5, 11, 11);
          } else if (scLow === "netatmo") {
            ctx.save(); ctx.translate(gx, gy); ctx.rotate(Math.PI / 4);
            ctx.fillRect(-5, -5, 10, 10); ctx.strokeRect(-5, -5, 10, 10);
            ctx.restore();
          } else {
            ctx.beginPath(); ctx.arc(gx, gy, 6, 0, Math.PI * 2); ctx.fill(); ctx.stroke();
          }
          if (isNull) {
            ctx.fillStyle = "#fff"; ctx.font = "bold 9px sans-serif";
            ctx.textAlign = "center"; ctx.textBaseline = "middle";
            ctx.fillText("?", gx, gy + 0.5);
          }
          if (showGLabel) {
            const lTxt = isNull ? "?" : (val === 0 ? "0" : val.toFixed(1));
            ctx.font = "bold 9.5px sans-serif";
            const tw = ctx.measureText(lTxt).width;
            ctx.fillStyle = "rgba(15,23,42,0.86)";
            ctx.fillRect(gx + 8, gy - 7, tw + 7, 14);
            ctx.fillStyle = "#ffffff";
            ctx.textAlign = "left"; ctx.textBaseline = "middle";
            ctx.fillText(lTxt, gx + 11.5, gy);
          }
        }
      }

      // Badge & Hydraulic Legend
      ctx.fillStyle = "rgba(15,23,42,0.85)";
      ctx.fillRect(px + 12, py + 10, 50, 22);
      ctx.fillStyle = "#fff"; ctx.font = "bold 11px sans-serif";
      ctx.textAlign = "center"; ctx.textBaseline = "middle";
      ctx.fillText(k, px + 37, py + 21);

      drawLegendCardCanvas(ctx, px + pw - 188, py + 10, D.templates[k].title, D.templates[k].legend, D.temporal_layers);
      if (hasGauges && showGauges) {
        drawLegendCardCanvas(ctx, px + 10, py + 90, D.gauges.title, D.gauges.legend, null);
      }

      // Rain legend overlaid on map when target != mini
      const rLegInfo = rainLayerMetaFor(activeRainKey);
      if (activeRainKey !== "none" && rLegInfo && (rainTarget === "both" || rainTarget === k)) {
        const legEl = document.getElementById("rainLegend_" + k);
        const rRows = rLegInfo.legend || [];
        const rH = 14 + 16 + rRows.length * 14;
        const rPosX = px + 10;
        const rPosY = (legEl && legEl.getBoundingClientRect().height > 0)
          ? (topH + legEl.getBoundingClientRect().top - wsRect.top)
          : (py + ph - rH - 36);
        drawLegendCardCanvas(ctx, rPosX, rPosY, rLegInfo.title, rRows, null);
      }

      // Leaflet scale control
      const scaleEl = mapEl.querySelector(".leaflet-control-scale-line");
      if (scaleEl) {
        const sr = scaleEl.getBoundingClientRect();
        if (sr.width > 0 && sr.height > 0) {
          const sx = px + (sr.left - mr.left);
          const sy = py + (sr.top - mr.top);
          ctx.fillStyle = "rgba(255,255,255,0.86)";
          ctx.fillRect(sx, sy, sr.width, sr.height);
          ctx.strokeStyle = "#333333"; ctx.lineWidth = 1.6;
          ctx.beginPath();
          ctx.moveTo(sx, sy); ctx.lineTo(sx, sy + sr.height);
          ctx.lineTo(sx + sr.width, sy + sr.height); ctx.lineTo(sx + sr.width, sy);
          ctx.stroke();
          ctx.fillStyle = "#111111"; ctx.font = "bold 10px sans-serif";
          ctx.textAlign = "left"; ctx.textBaseline = "middle";
          ctx.fillText(String(scaleEl.textContent || "").trim(), sx + 5, sy + sr.height * 0.5);
        }
      }
      ctx.restore();
    }

    // Rain miniature card (bottom-left)
    const miniMeta = rainLayerMetaFor(activeRainKey);
    if (rainMiniCard && window.getComputedStyle(rainMiniCard).display !== "none" && activeRainKey !== "none" && miniMeta) {
      const rmR = rainMiniCard.getBoundingClientRect();
      if (rmR.width > 0 && rmR.height > 0) {
        const rx = rmR.left - wsRect.left;
        const ry = topH + (rmR.top - wsRect.top);
        ctx.fillStyle = "rgba(255,255,255,0.96)";
        ctx.fillRect(rx, ry, rmR.width, rmR.height);

        const rmHdr = rainMiniCard.querySelector(".rain-mini-hdr");
        if (rmHdr) {
          const hR = rmHdr.getBoundingClientRect();
          ctx.fillStyle = "#f1f5f9"; ctx.fillRect(rx, ry, rmR.width, hR.height);
          ctx.strokeStyle = "#cbd5e1"; ctx.lineWidth = 1;
          ctx.beginPath(); ctx.moveTo(rx, ry + hR.height); ctx.lineTo(rx + rmR.width, ry + hR.height); ctx.stroke();
          ctx.fillStyle = "#0f172a"; ctx.font = "bold 11px sans-serif";
          ctx.textAlign = "left"; ctx.textBaseline = "middle";
          ctx.fillText(String(rainMiniTitle.textContent || ""), rx + 8, ry + hR.height * 0.5);
        }

        if (!rainMiniCard.classList.contains("collapsed")) {
          const biR = rainMiniBox.getBoundingClientRect();
          const bx = biR.left - wsRect.left;
          const by = topH + (biR.top - wsRect.top);
          const bw = biR.width;
          const bh = biR.height;
          ctx.fillStyle = "#f8fafc"; ctx.fillRect(bx, by, bw, bh);
          ctx.save();
          ctx.beginPath(); ctx.rect(bx, by, bw, bh); ctx.clip();
          if (isImageOriginClean(rainMiniImg)) {
            const prevSmooth = ctx.imageSmoothingEnabled;
            ctx.imageSmoothingEnabled = false;
            try { ctx.drawImage(rainMiniImg, bx, by, bw, bh); } catch (e) {}
            ctx.imageSmoothingEnabled = prevSmooth;
          }
          const rb = rainLayerBoundsFor(activeRainKey);
          if (rb && rb.length >= 2) {
            const sw = rb[0], ne = rb[1];
            const dLon = Math.max(1e-6, ne[1] - sw[1]);
            const mS = latToMercY(sw[0]);
            const mN = latToMercY(ne[0]);
            const dMercY = Math.max(1e-9, mN - mS);
            let minX = bx + bw, maxX = bx, minY = by + bh, maxY = by;
            for (const ring of (D.valid_zone_rings || [])) {
              if (!ring.length) continue;
              ctx.beginPath();
              ring.forEach((pt, idx) => {
                const cx = bx + ((pt[1] - sw[1]) / dLon) * bw;
                const cy = by + ((mN - latToMercY(pt[0])) / dMercY) * bh;
                if (cx < minX) minX = cx; if (cx > maxX) maxX = cx;
                if (cy < minY) minY = cy; if (cy > maxY) maxY = cy;
                if (idx === 0) ctx.moveTo(cx, cy); else ctx.lineTo(cx, cy);
              });
              ctx.closePath();
              ctx.fillStyle = "rgba(220,38,38,0.18)"; ctx.fill();
              ctx.strokeStyle = "#ffffff"; ctx.lineWidth = 3.6; ctx.stroke();
              ctx.strokeStyle = "#dc2626"; ctx.lineWidth = 1.7; ctx.stroke();
            }
            if (maxX >= minX && Math.max((maxX - minX) / Math.max(1, bw), (maxY - minY) / Math.max(1, bh)) < 0.12) {
              const cx = (minX + maxX) * 0.5, cy = (minY + maxY) * 0.5;
              ctx.beginPath(); ctx.arc(cx, cy, 8, 0, Math.PI * 2);
              ctx.strokeStyle = "#ffffff"; ctx.lineWidth = 3.2; ctx.stroke();
              ctx.strokeStyle = "#dc2626"; ctx.lineWidth = 1.5; ctx.stroke();
            }
          }
          // North arrow badge
          ctx.fillStyle = "rgba(255,255,255,0.9)";
          ctx.fillRect(bx + 4, by + 4, 24, 14);
          ctx.strokeStyle = "#94a3b8"; ctx.lineWidth = 0.8;
          ctx.strokeRect(bx + 4, by + 4, 24, 14);
          ctx.fillStyle = "#0f172a"; ctx.font = "bold 9px sans-serif";
          ctx.textAlign = "center"; ctx.textBaseline = "middle";
          ctx.fillText("N ↑", bx + 16, by + 11);
          ctx.restore();
          ctx.strokeStyle = "#94a3b8"; ctx.lineWidth = 1;
          ctx.strokeRect(bx, by, bw, bh);

          const rlR = rainMiniLegend.getBoundingClientRect();
          const legRows = (miniMeta.legend || []);
          if (rlR.width > 0 && legRows.length) {
            const sepX = rlR.left - wsRect.left;
            const lyTop = topH + (rlR.top - wsRect.top);
            ctx.strokeStyle = "#e2e8f0"; ctx.lineWidth = 1;
            ctx.beginPath(); ctx.moveTo(sepX, lyTop); ctx.lineTo(sepX, lyTop + rlR.height); ctx.stroke();
            const rowH = Math.min(13, Math.max(9, (rlR.height - 2) / legRows.length));
            const totalLegH = legRows.length * rowH;
            let cy = lyTop + Math.max(0, (rlR.height - totalLegH) * 0.5);
            ctx.font = "9.5px sans-serif";
            ctx.textAlign = "left"; ctx.textBaseline = "middle";
            for (const item of legRows) {
              ctx.fillStyle = item.color;
              ctx.fillRect(sepX + 7, cy + rowH * 0.5 - 4, 10, 8);
              ctx.strokeStyle = "#555"; ctx.lineWidth = 0.7;
              ctx.strokeRect(sepX + 7, cy + rowH * 0.5 - 4, 10, 8);
              ctx.fillStyle = "#0f172a";
              ctx.fillText(String(item.label || "").slice(0, 18), sepX + 21, cy + rowH * 0.5);
              cy += rowH;
            }
          }
        }
        ctx.strokeStyle = "#cbd5e1"; ctx.lineWidth = 1;
        ctx.strokeRect(rx, ry, rmR.width, rmR.height);
      }
    }

    // Hyetograph floating card
    if (hyetoCard && window.getComputedStyle(hyetoCard).display !== "none" && !hyetoCard.classList.contains("collapsed")) {
      const hyR = hyetoCard.getBoundingClientRect();
      const hcCvs = document.getElementById("hyetoCanvas");
      const hx = hyR.left - wsRect.left;
      const hy = topH + (hyR.top - wsRect.top);
      ctx.fillStyle = "#ffffff"; ctx.fillRect(hx, hy, hyR.width, hyR.height);
      const hdrEl = hyetoCard.querySelector(".hyeto-hdr");
      if (hdrEl) {
        const hdR = hdrEl.getBoundingClientRect();
        ctx.fillStyle = "#f1f5f9"; ctx.fillRect(hx, hy, hyR.width, hdR.height);
        ctx.strokeStyle = "#cbd5e1"; ctx.lineWidth = 1;
        ctx.beginPath(); ctx.moveTo(hx, hy + hdR.height); ctx.lineTo(hx + hyR.width, hy + hdR.height); ctx.stroke();
        ctx.fillStyle = "#0f172a"; ctx.font = "bold 11px sans-serif";
        ctx.textAlign = "left"; ctx.textBaseline = "middle";
        ctx.fillText("Hyetogramme (Brut Cyan / Net Magenta)", hx + 8, hy + hdR.height * 0.5);
      }
      const hWrap = document.getElementById("hyetoCanvasWrap").getBoundingClientRect();
      try {
        ctx.drawImage(hcCvs, hWrap.left - wsRect.left, topH + (hWrap.top - wsRect.top), hWrap.width, hWrap.height);
      } catch (e) {}
      ctx.strokeStyle = "#cbd5e1"; ctx.lineWidth = 1;
      ctx.strokeRect(hx, hy, hyR.width, hyR.height);
    }

    // Time badge floating inside map workspace
    const tdEl = document.getElementById("timeDisplay");
    if (tdEl) {
      const tdR = tdEl.getBoundingClientRect();
      const tTxt = tdEl.textContent || "";
      if (tdR.width > 0 && tdR.height > 0 && tTxt) {
        const tx = tdR.left - wsRect.left;
        const ty = topH + (tdR.top - wsRect.top);
        const tw = tdR.width;
        const th = tdR.height;
        const rad = Math.min(6, tw * 0.5, th * 0.5);
        ctx.beginPath();
        ctx.moveTo(tx + rad, ty);
        ctx.lineTo(tx + tw - rad, ty);
        ctx.quadraticCurveTo(tx + tw, ty, tx + tw, ty + rad);
        ctx.lineTo(tx + tw, ty + th - rad);
        ctx.quadraticCurveTo(tx + tw, ty + th, tx + tw - rad, ty + th);
        ctx.lineTo(tx + rad, ty + th);
        ctx.quadraticCurveTo(tx, ty + th, tx, ty + th - rad);
        ctx.lineTo(tx, ty + rad);
        ctx.quadraticCurveTo(tx, ty, tx + rad, ty);
        ctx.closePath();
        ctx.fillStyle = "rgba(15, 23, 42, 0.92)";
        ctx.fill();
        ctx.strokeStyle = "rgba(255, 255, 255, 0.28)";
        ctx.lineWidth = 1;
        ctx.stroke();
        ctx.fillStyle = "#f8fafc";
        ctx.font = "bold 14px Consolas, monospace";
        ctx.textAlign = "center";
        ctx.textBaseline = "middle";
        ctx.fillText(tTxt, tx + tw * 0.5, ty + th * 0.5);
      }
    }
    ctx.restore();
  }

  document.getElementById("btnStartVideoExport").onclick = async () => {
    if (videoExportRunning || !D.frames.length) return;
    if (typeof MediaRecorder === "undefined" || !HTMLCanvasElement.prototype.captureStream) {
      alert("Ce navigateur ne supporte pas MediaRecorder / captureStream pour l'export video.");
      return;
    }
    if (playing) togglePlay();
    videoExportRunning = true;
    videoExportCancel = false;

    const btnStart = document.getElementById("btnStartVideoExport");
    const btnCancel = document.getElementById("btnCancelVideoExport");
    const statusEl = document.getElementById("videoExportStatus");
    const progEl = document.getElementById("videoExportProgress");
    const dlLink = document.getElementById("videoDownloadLink");
    if (dlLink) dlLink.style.display = "none";
    if (lastExportUrl) { URL.revokeObjectURL(lastExportUrl); lastExportUrl = null; }
    progEl.style.width = "0%";
    btnStart.disabled = true; btnCancel.style.display = "inline-block";

    const exportFps = Math.max(1, parseInt(document.getElementById("exportFpsSelect").value, 10) || 5);
    const targetW = parseInt(document.getElementById("exportQualitySelect").value, 10) || 0;
    const appRect = document.querySelector(".workspace").getBoundingClientRect();
    const rawW = Math.max(1, appRect.width);
    const rawH = Math.max(1, appRect.height + 56);
    const resScale = targetW > 0 ? Math.max(1.0, targetW / rawW) : 1.0;
    const outW = Math.max(640, Math.floor((rawW * resScale) / 2) * 2);
    const outH = Math.max(360, Math.floor((rawH * resScale) / 2) * 2);
    const targetBps = targetW >= 2560 ? 24000000 : (targetW >= 1920 ? 16000000 : 12000000);

    const compCvs = document.createElement("canvas");
    compCvs.width = outW; compCvs.height = outH;
    compCvs.style.cssText = "position:fixed;left:-99999px;top:0;pointer-events:none;";
    document.body.appendChild(compCvs);

    await setFrame(winStartIdx);
    if (rainMiniCard && window.getComputedStyle(rainMiniCard).display !== "none" && rainMiniImg && rainMiniImg.decode) {
      await Promise.race([rainMiniImg.decode().catch(() => {}), waitMs(120)]);
    }
    await nextAnimFrame();
    composeDashboardToCanvas(compCvs);

    const mimeCandidates = [
      "video/webm;codecs=vp9",
      "video/webm;codecs=vp8",
      "video/webm",
      "video/mp4"
    ];
    let chosenMime = "";
    for (const mc of mimeCandidates) {
      if (MediaRecorder.isTypeSupported(mc)) { chosenMime = mc; break; }
    }
    const ext = chosenMime.includes("mp4") ? "mp4" : "webm";
    const stream = compCvs.captureStream(exportFps);
    const vTrack = stream.getVideoTracks()[0];
    const chunks = [];
    let recError = null;
    const rec = new MediaRecorder(stream, chosenMime ? { mimeType: chosenMime, videoBitsPerSecond: targetBps } : { videoBitsPerSecond: targetBps });
    rec.ondataavailable = (ev) => { if (ev.data && ev.data.size > 0) chunks.push(ev.data); };
    rec.onerror = (ev) => {
      recError = (ev && ev.error && ev.error.message) || "Erreur MediaRecorder";
      statusEl.textContent = "Erreur : " + recError;
    };
    const stoppedPromise = new Promise((res) => { rec.onstop = res; });

    rec.start(1000);
    const total = Math.max(1, winEndIdx - winStartIdx + 1);
    const frameWaitMs = Math.max(40, Math.round(1000 / exportFps));
    try {
      for (let fi = winStartIdx; fi <= winEndIdx; fi++) {
        if (videoExportCancel || recError) break;
        await setFrame(fi);
        if (rainMiniCard && window.getComputedStyle(rainMiniCard).display !== "none" && rainMiniImg && rainMiniImg.decode) {
          await Promise.race([rainMiniImg.decode().catch(() => {}), waitMs(80)]);
        }
        await nextAnimFrame();
        await nextAnimFrame();
        composeDashboardToCanvas(compCvs);
        if (vTrack && typeof vTrack.requestFrame === "function") vTrack.requestFrame();
        const done = fi - winStartIdx + 1;
        progEl.style.width = Math.round((done / total) * 100) + "%";
        statusEl.textContent = "Capture " + done + " / " + total + " (" + ext.toUpperCase() + ")";
        await waitMs(frameWaitMs);
      }
    } finally {
      try { if (rec.state !== "inactive") rec.stop(); } catch (e) {}
      await stoppedPromise;
      try { stream.getTracks().forEach((t) => t.stop()); } catch (e) {}
      compCvs.remove();
      videoExportRunning = false;
      if (isWebGL) getVisibleKeys().forEach((k) => drawWebGL(k));
      btnStart.disabled = false;
      btnCancel.style.display = "none";
      if (!videoExportCancel && !recError && chunks.length) {
        const blob = new Blob(chunks, { type: chosenMime || ("video/" + ext) });
        lastExportUrl = URL.createObjectURL(blob);
        const tsTag = new Date().toISOString().replace(/[:.]/g, "-").slice(0, 19);
        const fname = "cartino2d_dashboard_" + tsTag + "." + ext;
        const mb = (blob.size / 1048576).toFixed(1);
        if (dlLink) {
          dlLink.href = lastExportUrl;
          dlLink.download = fname;
          dlLink.textContent = "Telecharger copie (" + fname + ", " + mb + " Mo)";
          dlLink.style.display = "inline-block";
        }
        let savedDirect = false;
        if (window.location.protocol === "http:" || window.location.protocol === "https:") {
          try {
            statusEl.textContent = "Enregistrement & conversion MP4 (PowerPoint)...";
            const resp = await fetch("/api/save_video?name=" + encodeURIComponent(fname), {
              method: "POST",
              headers: { "Content-Type": "application/octet-stream" },
              body: blob
            });
            if (resp.ok) {
              const info = await resp.json();
              if (info && info.ok) {
                savedDirect = true;
                const finalName = info.name || fname;
                const finalMb = info.size ? (info.size / 1048576).toFixed(1) : mb;
                if (dlLink && info.converted_mp4) {
                  dlLink.href = "/" + encodeURIComponent(finalName);
                  dlLink.download = finalName;
                  dlLink.textContent = "Telecharger copie MP4 (" + finalName + ", " + finalMb + " Mo)";
                }
                statusEl.textContent = (info.converted_mp4 ? "Enregistre (MP4 PowerPoint) : " : "Enregistre dans le dossier HTML : ") + finalName + " (" + finalMb + " Mo)";
              }
            }
          } catch (saveErr) {}
        }
        if (!savedDirect) {
          if (dlLink) dlLink.click();
          statusEl.textContent = "Telecharge (" + fname + ", " + mb + " Mo) — ouvrez via ouvrir_dashboard.bat pour enregistrer dans ce dossier";
        }
      } else if (recError) {
        statusEl.textContent = "Erreur export : " + recError;
        progEl.style.width = "0%";
      } else {
        statusEl.textContent = videoExportCancel ? "Export annule" : "Aucune image capturee (chunks=0)";
        progEl.style.width = "0%";
      }
    }
  };

  const STATE_HASH = (() => {
    const raw = String(D.titre_evt || "") + "|" + String(D.t0_utc_sec || "") + "|" + JSON.stringify(D.bounds_wgs84 || []);
    let h = 2166136261;
    for (let i = 0; i < raw.length; i++) {
      h ^= raw.charCodeAt(i);
      h = Math.imul(h, 16777619);
    }
    return (h >>> 0).toString(36);
  })();
  const STATE_STORAGE_KEY = "c2d_dash_state_" + STATE_HASH;
  const PREF_REMEMBER_KEY = "c2d_dash_remember_" + STATE_HASH;
  let rememberState = true;
  try { rememberState = (localStorage.getItem(PREF_REMEMBER_KEY) !== "0"); } catch (e) {}
  let stateRestoring = false;
  let saveTimer = null;

  const btnRememberState = document.getElementById("btnRememberState");
  const btnResetState = document.getElementById("btnResetState");
  function updateRememberBtnUI() {
    if (!btnRememberState) return;
    btnRememberState.textContent = rememberState ? "Memoriser: ON" : "Memoriser: OFF";
    btnRememberState.classList.toggle("active", rememberState);
  }
  updateRememberBtnUI();

  function collectDashboardState() {
    const activeViewBtn = document.querySelector("[data-view].active");
    const visKeys = getVisibleKeys();
    const refK = visKeys[0] || tplKeys[0];
    const refMap = refK ? maps[refK] : null;
    const c = refMap ? refMap.getCenter() : null;
    const z = refMap ? refMap.getZoom() : null;
    return {
      v: 1,
      view: activeViewBtn ? activeViewBtn.getAttribute("data-view") : "both",
      center: c ? { lat: Number(c.lat.toFixed(6)), lng: Number(c.lng.toFixed(6)) } : null,
      zoom: (typeof z === "number" && isFinite(z)) ? Number(z.toFixed(3)) : null,
      basemap: document.getElementById("basemapSelect").value,
      basemapBW: !!basemapBW,
      basemapOpacity: Math.round(basemapOpacity * 100),
      opacity: Math.round(currentOpacity * 100),
      showMesh: !!showMesh,
      meshOpacity: Math.round(meshOpacity * 100),
      activeRainKey: activeRainKey,
      rainTarget: rainTarget,
      rainOpacity: Math.round(rainOpacity * 100),
      showGauges: !!showGauges,
      speed: String(speedMul),
      tzMode: tzMode,
      offsetHydH: offsetHydH,
      offsetRainH: offsetRainH,
      offsetRadarH: offsetRadarH,
      offsetGaugesH: offsetGaugesH,
      offsetObsH: offsetObsH,
      winStartIdx: winStartIdx,
      winEndIdx: winEndIdx,
      curFrame: curFrame,
      rainMiniLarge: rainMiniCard.classList.contains("large"),
      rainMiniCollapsed: rainMiniCard.classList.contains("collapsed"),
      hyetoLarge: hyetoCard.classList.contains("large"),
      hyetoCollapsed: hyetoCard.classList.contains("collapsed"),
      intervOpen: !drawer.classList.contains("collapsed")
    };
  }

  function persistStateNow() {
    if (!rememberState || stateRestoring) return;
    const st = collectDashboardState();
    const body = JSON.stringify(st);
    try { localStorage.setItem(STATE_STORAGE_KEY, body); } catch (e) {}
    if (window.location.protocol === "http:" || window.location.protocol === "https:") {
      try {
        fetch("/api/state", {
          method: "POST",
          headers: { "Content-Type": "application/json" },
          body: body,
          keepalive: true
        }).catch(() => {});
      } catch (e) {}
    }
  }

  function scheduleSaveState(delayMs) {
    if (!rememberState || stateRestoring || playing || videoExportRunning) return;
    if (saveTimer !== null) clearTimeout(saveTimer);
    saveTimer = setTimeout(() => {
      saveTimer = null;
      persistStateNow();
    }, typeof delayMs === "number" ? delayMs : 350);
  }

  async function loadSavedState() {
    if (window.location.protocol === "http:" || window.location.protocol === "https:") {
      try {
        const resp = await fetch("/api/state", { cache: "no-store" });
        if (resp.ok) {
          const data = await resp.json();
          if (data && data.ok && data.state && typeof data.state === "object") {
            return data.state;
          }
        }
      } catch (e) {}
    }
    try {
      const raw = localStorage.getItem(STATE_STORAGE_KEY);
      if (raw) return JSON.parse(raw);
    } catch (e) {}
    return null;
  }

  function applyDashboardState(st) {
    if (!st || typeof st !== "object") return 0;
    stateRestoring = true;
    let targetFrame = 0;
    try {
      if (st.tzMode === "utc" || st.tzMode === "paris") {
        tzMode = st.tzMode;
        btnTzMode.textContent = tzMode === "utc" ? "Heure: UTC" : "Heure: Paris";
        btnTzMode.classList.toggle("active", tzMode === "paris");
        populateWindowSelects();
        for (const row of intervRows) {
          const uSec = getPointUtcSec(row.pt);
          row.el.textContent = uSec !== null ? formatUtcSec(uSec, false) : row.pt.dt_str;
        }
      }

      if (typeof st.basemap === "string" && (st.basemap === "none" || TILE_URLS[st.basemap])) {
        document.getElementById("basemapSelect").value = st.basemap;
        for (const k of tplKeys) {
          const m = maps[k];
          if (baseLayers[k]) m.removeLayer(baseLayers[k]);
          const nl = makeTileLayer(st.basemap);
          if (nl) nl.addTo(m);
          baseLayers[k] = nl;
        }
      }

      if (typeof st.basemapBW === "boolean") {
        basemapBW = st.basemapBW;
        btnBW.classList.toggle("active", basemapBW);
        for (const k of tplKeys) {
          const pane = document.getElementById("pane_" + k);
          if (pane) pane.classList.toggle("basemap-bw", basemapBW);
        }
      }

      if (typeof st.basemapOpacity === "number" && isFinite(st.basemapOpacity)) {
        const bp = Math.max(0, Math.min(100, Math.round(st.basemapOpacity)));
        basemapOpacity = bp / 100.0;
        document.getElementById("basemapOpacitySlider").value = String(bp);
        document.getElementById("basemapOpacityVal").textContent = bp + "%";
        for (const k of tplKeys) {
          if (baseLayers[k]) baseLayers[k].setOpacity(basemapOpacity);
        }
      }

      if (typeof st.opacity === "number" && isFinite(st.opacity)) {
        const op = Math.max(0, Math.min(100, Math.round(st.opacity)));
        currentOpacity = op / 100.0;
        document.getElementById("opacitySlider").value = String(op);
        document.getElementById("opacityVal").textContent = op + "%";
      }

      if (typeof st.showMesh === "boolean") {
        showMesh = st.showMesh;
        btnMesh.classList.toggle("active", showMesh);
      }
      if (typeof st.meshOpacity === "number" && isFinite(st.meshOpacity)) {
        const mp = Math.max(0, Math.min(100, Math.round(st.meshOpacity)));
        meshOpacity = mp / 100.0;
        document.getElementById("meshOpacitySlider").value = String(mp);
        document.getElementById("meshOpacityVal").textContent = mp + "%";
      }

      if (typeof st.activeRainKey === "string" && (st.activeRainKey === "none" || !!rainLayerMetaFor(st.activeRainKey))) {
        activeRainKey = st.activeRainKey;
        rainSelect.value = activeRainKey;
      }
      if (typeof st.rainTarget === "string" && ["mini", "HSF", "HWH", "both"].includes(st.rainTarget)) {
        rainTarget = st.rainTarget;
        rainTargetSelect.value = rainTarget;
      }
      if (typeof st.rainOpacity === "number" && isFinite(st.rainOpacity)) {
        const ro = Math.max(0, Math.min(100, Math.round(st.rainOpacity)));
        rainOpacity = ro / 100.0;
        document.getElementById("rainOpacitySlider").value = String(ro);
        document.getElementById("rainOpacityVal").textContent = ro + "%";
      }
      if (typeof st.showGauges === "boolean" && hasGauges) {
        showGauges = st.showGauges;
        const btg = document.getElementById("btnToggleGauges");
        if (btg) btg.classList.toggle("active", showGauges);
        refreshGaugeLegendUI();
      }
      refreshRainPlacement();

      if (typeof st.speed === "string" && parseFloat(st.speed) > 0) {
        const spSel = document.getElementById("speedSelect");
        if (Array.from(spSel.options).some((o) => o.value === st.speed)) {
          spSel.value = st.speed;
          speedMul = parseFloat(st.speed) || 1.0;
        }
      }

      if (typeof st.offsetHydH === "number" && isFinite(st.offsetHydH)) {
        offsetHydH = Math.max(-12, Math.min(12, st.offsetHydH));
        offsetHydInput.value = String(offsetHydH);
      }
      if (typeof st.offsetRainH === "number" && isFinite(st.offsetRainH)) {
        offsetRainH = Math.max(-12, Math.min(12, st.offsetRainH));
        offsetRainInput.value = String(offsetRainH);
      }
      if (typeof st.offsetRadarH === "number" && isFinite(st.offsetRadarH)) {
        offsetRadarH = Math.max(-12, Math.min(12, st.offsetRadarH));
        offsetRadarInput.value = String(offsetRadarH);
      }
      if (typeof st.offsetGaugesH === "number" && isFinite(st.offsetGaugesH)) {
        offsetGaugesH = Math.max(-12, Math.min(12, st.offsetGaugesH));
        offsetGaugesInput.value = String(offsetGaugesH);
      }
      if (typeof st.offsetObsH === "number" && isFinite(st.offsetObsH)) {
        offsetObsH = Math.max(-12, Math.min(12, st.offsetObsH));
        offsetObsInput.value = String(offsetObsH);
      }
      document.getElementById("btnToggleOffsets").classList.toggle(
        "active",
        offsetHydH !== 0 || offsetRainH !== 0 || offsetRadarH !== 0 || offsetGaugesH !== 0 || offsetObsH !== 0
      );

      if (D.frames.length) {
        const maxIdx = D.frames.length - 1;
        if (typeof st.winStartIdx === "number" && isFinite(st.winStartIdx)) {
          winStartIdx = Math.max(0, Math.min(maxIdx, Math.round(st.winStartIdx)));
        }
        if (typeof st.winEndIdx === "number" && isFinite(st.winEndIdx)) {
          winEndIdx = Math.max(winStartIdx, Math.min(maxIdx, Math.round(st.winEndIdx)));
        }
        slider.min = String(winStartIdx);
        slider.max = String(winEndIdx);
        winStartSelect.value = String(winStartIdx);
        winEndSelect.value = String(winEndIdx);
        if (typeof st.curFrame === "number" && isFinite(st.curFrame)) {
          targetFrame = Math.max(winStartIdx, Math.min(winEndIdx, Math.round(st.curFrame)));
        } else {
          targetFrame = winStartIdx;
        }
      }

      if (typeof st.rainMiniLarge === "boolean") rainMiniCard.classList.toggle("large", st.rainMiniLarge);
      if (typeof st.rainMiniCollapsed === "boolean") {
        rainMiniCard.classList.toggle("collapsed", st.rainMiniCollapsed);
        document.getElementById("btnRainMiniToggle").innerHTML = st.rainMiniCollapsed ? "+" : "&minus;";
      }
      updateMiniBoxGeometry(rainLayerBoundsFor(activeRainKey));
      if (typeof st.hyetoLarge === "boolean") hyetoCard.classList.toggle("large", st.hyetoLarge);
      if (typeof st.hyetoCollapsed === "boolean") {
        hyetoCard.classList.toggle("collapsed", st.hyetoCollapsed);
        document.getElementById("btnHyetoToggle").innerHTML = st.hyetoCollapsed ? "+" : "&minus;";
      }
      if (typeof st.intervOpen === "boolean") {
        drawer.classList.toggle("collapsed", !st.intervOpen);
      }

      const validView = (typeof st.view === "string" && (st.view === "both" || tplKeys.includes(st.view))) ? st.view : "both";
      document.querySelectorAll("[data-view]").forEach((b) => {
        b.classList.toggle("active", b.getAttribute("data-view") === validView);
      });
      tplKeys.forEach((k) => {
        const pane = document.getElementById("pane_" + k);
        if (pane) {
          if (validView === "both" || validView === k) pane.classList.remove("hidden");
          else pane.classList.add("hidden");
        }
      });

      syncLock = true;
      try {
        tplKeys.forEach((k) => maps[k].invalidateSize({ animate: false }));
        if (st.center && typeof st.center.lat === "number" && typeof st.center.lng === "number" && typeof st.zoom === "number" && isFinite(st.zoom)) {
          tplKeys.forEach((k) => maps[k].setView([st.center.lat, st.center.lng], st.zoom, { animate: false, noMoveStart: true }));
        }
      } finally {
        syncLock = false;
      }
    } finally {
      stateRestoring = false;
    }
    return targetFrame;
  }

  tplKeys.forEach((k) => {
    if (maps[k]) {
      maps[k].on("moveend zoomend", () => scheduleSaveState(350));
    }
  });
  [".toolbar", "#offsetsPanel", "#rainMiniCard", "#hyetoCard", ".timeline-bar"].forEach((sel) => {
    const el = document.querySelector(sel);
    if (!el) return;
    el.addEventListener("change", () => scheduleSaveState(250));
    el.addEventListener("input", () => scheduleSaveState(350));
    el.addEventListener("click", (ev) => {
      if (ev.target && ev.target.closest("#btnRememberState,#btnResetState,#btnExportVideo,#btnStartVideoExport,#btnCancelVideoExport")) return;
      scheduleSaveState(300);
    });
  });
  if (btnRememberState) {
    btnRememberState.onclick = () => {
      rememberState = !rememberState;
      try { localStorage.setItem(PREF_REMEMBER_KEY, rememberState ? "1" : "0"); } catch (e) {}
      updateRememberBtnUI();
      if (rememberState) persistStateNow();
    };
  }
  if (btnResetState) {
    btnResetState.onclick = async () => {
      stateRestoring = true;
      if (saveTimer !== null) { clearTimeout(saveTimer); saveTimer = null; }
      try { localStorage.removeItem(STATE_STORAGE_KEY); } catch (e) {}
      if (window.location.protocol === "http:" || window.location.protocol === "https:") {
        try { await fetch("/api/state_reset", { method: "POST" }); } catch (e) {}
      }
      window.location.reload();
    };
  }
  window.addEventListener("beforeunload", () => {
    if (rememberState && !stateRestoring) persistStateNow();
  });

  (async function boot() {
    if (isWebGL) {
      const [posBytes, idxBytes] = await Promise.all([
        inflateZlibB64(D.webgl.pos_b64),
        inflateZlibB64(D.webgl.idx_b64)
      ]);
      const posF32 = new Float32Array(posBytes.buffer, posBytes.byteOffset, posBytes.byteLength / 4);
      const idxU32 = new Uint32Array(idxBytes.buffer, idxBytes.byteOffset, idxBytes.byteLength / 4);
      tplKeys.forEach((k) => {
        const pal = D.webgl.palettes[k];
        if (pal) {
          glState[k] = createWebGLRenderer(maps[k], k, pal, posF32, idxU32);
        }
      });
      glReady = true;
    }
    let startFrame = 0;
    if (rememberState) {
      const saved = await loadSavedState();
      if (saved) startFrame = applyDashboardState(saved);
    }
    await setFrame(startFrame);
    if (isWebGL) getVisibleKeys().forEach((k) => drawWebGL(k));
  })();
})();
</script>
</body>
</html>
"""


def _encode_layer_frames_b64(out_dir, layer_rel_dir, frames_meta):
    """Read PNG overlays of a layer and encode each as a data URI for standalone HTML."""
    uris = []
    for fr in frames_meta:
        idx = int(fr["idx"])
        png_path = os.path.join(out_dir, layer_rel_dir, f"frame_{idx:05d}.png")
        if os.path.exists(png_path):
            with open(png_path, "rb") as fh:
                uris.append("data:image/png;base64," + base64.b64encode(fh.read()).decode("ascii"))
        else:
            uris.append("")
    return uris


LOCAL_SERVER_SCRIPT_TEMPLATE = r'''"""Mini serveur HTTP local pour le dashboard Cartino2D (enregistrement video direct)."""

import functools
import http.server
import json
import os
import re
import shutil
import socketserver
import subprocess
import sys
import threading
import urllib.parse
import webbrowser

SERVE_DIR = os.path.dirname(os.path.abspath(__file__))
STATE_FILE = os.path.join(SERVE_DIR, "dashboard_state.json")
EMBEDDED_FFMPEG = r"__EMBEDDED_FFMPEG__"


def _find_ffmpeg():
    cands = [
        EMBEDDED_FFMPEG,
        shutil.which("ffmpeg") or "",
        r"C:\Program Files\Shotcut\ffmpeg.exe",
        r"C:\OSGeo4W\bin\ffmpeg.exe",
        r"C:\ffmpeg\bin\ffmpeg.exe",
    ]
    for c in cands:
        if c and os.path.isfile(c):
            return c
    return None


def _sanitize_video_filename(raw_name):
    base = os.path.basename(str(raw_name or "")).strip()
    base = re.sub(r"[^A-Za-z0-9._-]+", "_", base).lstrip(".")
    if not base:
        base = "cartino2d_dashboard.webm"
    low = base.lower()
    if not (low.endswith(".webm") or low.endswith(".mp4")):
        base += ".webm"
    return base


class DashboardHTTPServer(socketserver.ThreadingMixIn, http.server.HTTPServer):
    daemon_threads = True
    allow_reuse_address = True


class DashboardRequestHandler(http.server.SimpleHTTPRequestHandler):
    def end_headers(self):
        self.send_header("Cache-Control", "no-store")
        self.send_header("Access-Control-Allow-Origin", "*")
        super().end_headers()

    def log_message(self, format, *args):
        return

    def _send_json(self, code, obj):
        body = json.dumps(obj, ensure_ascii=False).encode("utf-8")
        self.send_response(code)
        self.send_header("Content-Type", "application/json; charset=utf-8")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_OPTIONS(self):
        self.send_response(204)
        self.send_header("Access-Control-Allow-Methods", "GET, POST, OPTIONS")
        self.send_header("Access-Control-Allow-Headers", "Content-Type")
        self.end_headers()

    def do_GET(self):
        parsed = urllib.parse.urlsplit(self.path)
        if parsed.path == "/api/ping":
            self._send_json(200, {"ok": True, "dir": SERVE_DIR})
            return
        if parsed.path == "/api/state":
            if os.path.exists(STATE_FILE):
                try:
                    with open(STATE_FILE, "r", encoding="utf-8") as fh:
                        data = json.load(fh)
                    self._send_json(200, {"ok": True, "state": data})
                except Exception as exc:
                    self._send_json(500, {"ok": False, "error": str(exc)})
            else:
                self._send_json(200, {"ok": True, "state": None})
            return
        super().do_GET()

    def do_POST(self):
        parsed = urllib.parse.urlsplit(self.path)
        if parsed.path == "/api/state":
            try:
                length = int(self.headers.get("Content-Length", "-1"))
            except ValueError:
                length = -1
            if length < 0 or length > 524288:
                self._send_json(400, {"ok": False, "error": "Invalid Content-Length"})
                return
            raw = self.rfile.read(length)
            try:
                state_obj = json.loads(raw.decode("utf-8"))
                if not isinstance(state_obj, dict):
                    raise ValueError("State must be JSON object")
                tmp_path = STATE_FILE + ".tmp"
                with open(tmp_path, "w", encoding="utf-8") as fh:
                    json.dump(state_obj, fh, ensure_ascii=False, indent=2)
                os.replace(tmp_path, STATE_FILE)
            except Exception as exc:
                self._send_json(400, {"ok": False, "error": str(exc)})
                return
            self._send_json(200, {"ok": True})
            return
        if parsed.path == "/api/state_reset":
            try:
                if os.path.exists(STATE_FILE):
                    os.remove(STATE_FILE)
            except OSError as exc:
                self._send_json(500, {"ok": False, "error": str(exc)})
                return
            self._send_json(200, {"ok": True})
            return
        if parsed.path != "/api/save_video":
            self._send_json(404, {"ok": False, "error": "Not found"})
            return
        qs = urllib.parse.parse_qs(parsed.query)
        safe_name = _sanitize_video_filename((qs.get("name") or [""])[0])
        try:
            length = int(self.headers.get("Content-Length", "-1"))
        except ValueError:
            length = -1
        if length < 0:
            self._send_json(411, {"ok": False, "error": "Content-Length required"})
            return

        out_path = os.path.join(SERVE_DIR, safe_name)
        remaining = length
        written = 0
        chunk_size = 1048576
        try:
            with open(out_path, "wb") as fh:
                while remaining > 0:
                    chunk = self.rfile.read(min(chunk_size, remaining))
                    if not chunk:
                        break
                    fh.write(chunk)
                    written += len(chunk)
                    remaining -= len(chunk)
        except OSError as exc:
            self._send_json(500, {"ok": False, "error": str(exc)})
            return

        if written != length:
            self._send_json(400, {"ok": False, "error": "Incomplete upload"})
            return

        print(f"[Dashboard Server] Video recue : {out_path} ({written} octets)", flush=True)
        final_name = safe_name
        final_path = out_path
        final_size = written
        converted_mp4 = False

        if safe_name.lower().endswith(".webm"):
            ff_exe = _find_ffmpeg()
            if ff_exe:
                mp4_name = os.path.splitext(safe_name)[0] + ".mp4"
                mp4_path = os.path.join(SERVE_DIR, mp4_name)
                cmd = [
                    ff_exe, "-y", "-fflags", "+genpts", "-i", out_path,
                    "-c:v", "libx264", "-pix_fmt", "yuv420p", "-crf", "18", "-preset", "fast",
                    "-vf", "scale=trunc(iw/2)*2:trunc(ih/2)*2",
                    "-movflags", "+faststart", mp4_path,
                ]
                try:
                    proc = subprocess.run(
                        cmd,
                        capture_output=True,
                        timeout=300,
                        creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0),
                    )
                    if proc.returncode == 0 and os.path.isfile(mp4_path) and os.path.getsize(mp4_path) > 0:
                        try:
                            os.remove(out_path)
                        except OSError:
                            pass
                        final_name = mp4_name
                        final_path = mp4_path
                        final_size = os.path.getsize(mp4_path)
                        converted_mp4 = True
                        print(f"[Dashboard Server] Converti en MP4 PowerPoint : {mp4_path} ({final_size} octets)", flush=True)
                    else:
                        print("[Dashboard Server] Avertissement ffmpeg, WebM conserve.", flush=True)
                except Exception as exc:
                    print(f"[Dashboard Server] Conversion MP4 ignoree ({exc}), WebM conserve.", flush=True)

        self._send_json(200, {
            "ok": True,
            "name": final_name,
            "path": final_path,
            "size": final_size,
            "converted_mp4": converted_mp4,
        })


def main():
    no_browser = "--no-browser" in sys.argv[1:]
    handler = functools.partial(DashboardRequestHandler, directory=SERVE_DIR)
    server = DashboardHTTPServer(("127.0.0.1", 0), handler)
    port = server.server_address[1]
    base_url = f"http://127.0.0.1:{port}"
    dash_url = f"{base_url}/dashboard.html"
    print(f"READY {base_url}", flush=True)
    print(f"[Dashboard Server] Dossier : {SERVE_DIR}", flush=True)
    print(f"[Dashboard Server] URL     : {dash_url}", flush=True)
    print("[Dashboard Server] Laissez cette fenetre ouverte pour enregistrer les videos dans ce dossier (Ctrl+C pour fermer).", flush=True)
    if not no_browser:
        threading.Timer(0.4, webbrowser.open, args=(dash_url,)).start()
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        pass
    finally:
        server.server_close()


if __name__ == "__main__":
    main()
'''


def write_local_server_launcher(out_dir, ffmpeg_exe=None):
    """Write _serve_dashboard.py and ouvrir_dashboard.bat alongside dashboard.html."""
    srv_path = os.path.join(out_dir, "_serve_dashboard.py")
    ff_val = os.path.normpath(str(ffmpeg_exe)) if ffmpeg_exe else ""
    srv_src = LOCAL_SERVER_SCRIPT_TEMPLATE.replace("__EMBEDDED_FFMPEG__", ff_val.replace("\\", "\\\\"))
    with open(srv_path, "w", encoding="utf-8") as fh:
        fh.write(srv_src)

    py_exe = os.path.normpath(sys.executable) if sys.executable else ""
    bat_lines = [
        "@echo off",
        "setlocal",
        'cd /d "%~dp0"',
        f'set "PY_EMB={py_exe}"',
        'if exist "%PY_EMB%" (',
        '  "%PY_EMB%" "_serve_dashboard.py"',
        "  goto :eof",
        ")",
        "where python >nul 2>nul && (",
        '  python "_serve_dashboard.py"',
        "  goto :eof",
        ")",
        "where py >nul 2>nul && (",
        '  py -3 "_serve_dashboard.py"',
        "  goto :eof",
        ")",
        'echo Python introuvable, ouverture directe de dashboard.html (telechargement classique).',
        'start "" "dashboard.html"',
    ]
    bat_path = os.path.join(out_dir, "ouvrir_dashboard.bat")
    with open(bat_path, "w", encoding="utf-8", newline="\r\n") as fh:
        fh.write("\n".join(bat_lines) + "\n")
    return bat_path


def _encode_logo_data_uri(path):
    """Encode a logo file (.png, .jpg, .webp, .svg) as a data URI, auto-cropping raster margins."""
    if not path or not os.path.exists(path):
        return None
    ext = os.path.splitext(path)[1].lower().lstrip(".")
    mime_map = {
        "png": "image/png",
        "webp": "image/webp",
        "svg": "image/svg+xml",
        "jpg": "image/jpeg",
        "jpeg": "image/jpeg",
    }
    if ext in ("png", "jpg", "jpeg", "webp"):
        try:
            with Image.open(path) as src_im:
                im = src_im.convert("RGBA")
                arr = np.asarray(im)
                mask = (arr[:, :, 3] > 15) & (
                    (arr[:, :, 0] < 245) | (arr[:, :, 1] < 245) | (arr[:, :, 2] < 245)
                )
                if mask.any():
                    ys, xs = np.where(mask)
                    pad = 2
                    x0 = max(0, int(xs.min()) - pad)
                    y0 = max(0, int(ys.min()) - pad)
                    x1 = min(im.width, int(xs.max()) + 1 + pad)
                    y1 = min(im.height, int(ys.max()) + 1 + pad)
                    im = im.crop((x0, y0, x1, y1))
                buf = io.BytesIO()
                im.save(buf, format="PNG", optimize=True)
                b64 = base64.b64encode(buf.getvalue()).decode("ascii")
                return f"data:image/png;base64,{b64}"
        except Exception:
            pass
    mime = mime_map.get(ext, "image/jpeg")
    with open(path, "rb") as fh:
        b64 = base64.b64encode(fh.read()).decode("ascii")
    return f"data:{mime};base64,{b64}"


def write_dashboard_files(
    out_dir, titre_evt, fps_defaut, bounds_wgs84, polygons, crs_epsg,
    frames_meta, templates_meta, temporal_layers, hyeto_dict, logo_file=None,
    standalone_html=True, rain_layers_meta=None, render_mode="png", webgl_data=None,
    rain_bounds_wgs84=None, t0_utc_sec=None, radar_ext_data=None, gauges_data=None,
    ffmpeg_exe=None, logo_files=None
):
    """Write standalone dashboard.html or linked files supporting PNG and WebGL modes."""
    os.makedirs(out_dir, exist_ok=True)
    raw_logos = []
    if logo_files:
        raw_logos.extend(logo_files if isinstance(logo_files, (list, tuple)) else [logo_files])
    elif logo_file:
        raw_logos.extend(logo_file if isinstance(logo_file, (list, tuple)) else [logo_file])

    logo_data_uris = []
    seen_paths = set()
    for lp in raw_logos:
        if not lp or lp in seen_paths:
            continue
        seen_paths.add(lp)
        uri = _encode_logo_data_uri(lp)
        if uri:
            logo_data_uris.append(uri)
    logo_data_uri = logo_data_uris[0] if logo_data_uris else None

    payload = {
        "titre_evt": str(titre_evt or "Cartino2D").replace("\\n", "\n"),
        "fps_defaut": int(fps_defaut),
        "render_mode": render_mode,
        "t0_utc_sec": t0_utc_sec,
        "bounds_wgs84": bounds_wgs84,
        "rain_bounds_wgs84": rain_bounds_wgs84 or bounds_wgs84,
        "valid_zone_rings": _polygons_to_wgs84_coords(polygons, crs_epsg),
        "frames": frames_meta,
        "templates": templates_meta,
        "rain_layers": rain_layers_meta or {},
        "radar_ext": radar_ext_data,
        "gauges": gauges_data,
        "temporal_layers": temporal_layers,
        "hyeto": hyeto_dict,
        "logo_data_uri": logo_data_uri,
        "logo_data_uris": logo_data_uris,
    }
    if render_mode == "webgl" and webgl_data is not None:
        payload["webgl"] = webgl_data

    if standalone_html:
        frames_b64 = {}
        if render_mode != "webgl":
            for k, t_info in templates_meta.items():
                frames_b64[k] = _encode_layer_frames_b64(out_dir, t_info["dir"], frames_meta)
        for rk, r_info in (rain_layers_meta or {}).items():
            frames_b64[rk] = _encode_layer_frames_b64(out_dir, r_info["dir"], frames_meta)
        if radar_ext_data and radar_ext_data.get("frames"):
            frames_b64["RADAR_EXT"] = _encode_layer_frames_b64(
                out_dir, radar_ext_data["dir"], radar_ext_data["frames"]
            )
        payload["frames_b64"] = frames_b64

    first_line = payload["titre_evt"].splitlines()[0] if payload["titre_evt"] else "Cartino2D Dashboard"
    html_text = DASHBOARD_HTML_TEMPLATE.replace("__PAGE_TITLE__", html.escape(first_line))
    html_path = os.path.join(out_dir, "dashboard.html")

    write_local_server_launcher(out_dir, ffmpeg_exe=ffmpeg_exe)

    if standalone_html:
        raw_json = json.dumps(payload, ensure_ascii=False).replace("</", "<\\/")
        html_text = html_text.replace(
            '<script src="dashboard_data.js"></script>',
            f"<script>window.DASHBOARD_DATA = {raw_json};</script>",
        )
        with open(html_path, "w", encoding="utf-8") as fh:
            fh.write(html_text)
        return html_path, None

    data_js_path = os.path.join(out_dir, "dashboard_data.js")
    with open(data_js_path, "w", encoding="utf-8") as fh:
        fh.write("window.DASHBOARD_DATA = ")
        json.dump(payload, fh, ensure_ascii=False)
        fh.write(";\n")
    with open(html_path, "w", encoding="utf-8") as fh:
        fh.write(html_text)
    return html_path, data_js_path


def main():
    if len(sys.argv) < 2:
        raise SystemExit("Usage: Cartino2D_Etape18_Dashboard_python.py <config_dashboard.json>")

    with open(sys.argv[1], "r", encoding="utf-8") as fh:
        cfg = json.load(fh)

    res_file = cfg["res_file"]
    out_dir = cfg["out_dir"]
    crs_epsg = int(cfg.get("crs_epsg", 2154))
    max_frames = cfg.get("max_frames")
    mode_rendu = str(cfg.get("mode_rendu", "png")).strip().lower()
    if mode_rendu not in ("png", "webgl"):
        raise ValueError(f"mode_rendu inconnu : {mode_rendu} (attendu: 'png' ou 'webgl')")

    polygons = load_valid_zone_polygons(cfg.get("valid_zone_file"))
    oh_pts = load_point_coords(cfg.get("ouv_hydrau_file"))
    oh_buf_m = float(cfg.get("ouv_hydrau_buf_m", 15.0))
    rain_data = load_spatial_rain_txt(cfg.get("pluie_file"))

    with open(res_file, "rb") as fh:
        header = read_serafin_header(fh)
        data_start, frame_bytes, n_frames = get_serafin_layout(fh, header)
        if max_frames is not None:
            n_frames = min(n_frames, int(max_frames))

        t0_dt = parse_datetime_value(cfg.get("t0_override")) if cfg.get("t0_override") else header["t0"]
        temporal_layers = load_temporal_layers_rich(
            cfg.get("couches_temporelles"), polygons=polygons, crs_epsg=crs_epsg, t0_dt=t0_dt
        )

        ikle = header["ikle"]
        tri = mtri.Triangulation(header["x"], header["y"], ikle)
        if polygons:
            bounds_src = compute_zone_bounds(polygons, margin_ratio=0.02)
        else:
            bounds_src = (
                float(header["x"].min()),
                float(header["x"].max()),
                float(header["y"].min()),
                float(header["y"].max()),
            )

        runoff_idx = None
        if cfg.get("show_runoff_inset", False):
            runoff_candidates = [
                cfg.get("runoff_var", "ACC RUNOFF"),
                "ACC. RUNOFF",
                "ACC RUNOFF",
                "CUMULATED RUNOFF",
                "RUISSELLEMENT",
                "PLUIE NETTE",
                "NET RAINFALL",
            ]
            runoff_idx = try_match_variable_index(header["var_names"], runoff_candidates)
            if runoff_idx is not None:
                print(
                    f"[Python] Variable pluie nette / runoff detectee : '{header['var_names'][runoff_idx]}'",
                    flush=True,
                )
            else:
                print(
                    f"[Python] Avertissement : aucune variable ACC RUNOFF trouvee dans {header['var_names']}",
                    flush=True,
                )

        webgl_geom = None
        rain_bounds_wgs84 = None
        if mode_rendu == "webgl":
            webgl_geom = build_webgl_mesh_geometry(
                header["x"], header["y"], ikle, crs_epsg, polygons=polygons
            )
            bounds_wgs84 = webgl_geom["bounds_wgs84"]
            orig_node_idx = webgl_geom["orig_node_idx"]
            eval_x = webgl_geom["node_x"]
            eval_y = webgl_geom["node_y"]
            print(
                f"[Python] Mode WebGL maillage : {webgl_geom['n_nodes']} noeuds, "
                f"{webgl_geom['n_tris']} triangles",
                flush=True,
            )
            if runoff_idx is not None or rain_data is not None:
                _tri_idx, valid_mask, _, _, _, rain_bounds_wgs84, _, x_src, y_src = build_mercator_grid_lookup(
                    tri, bounds_src, crs_epsg, polygons=polygons, max_dim=260
                )
                grid_ny = valid_mask.shape[0]
            else:
                _tri_idx = valid_mask = x_src = y_src = None
                grid_ny = 0
        else:
            res_source_path = (
                cfg.get("mnt_final_file") or cfg.get("mnt_nat_file") or cfg.get("bottom_clean_file")
            )
            raw_res_m = get_raster_resolution_m(res_source_path) if res_source_path else None
            target_res_m = max(1.0, raw_res_m) if raw_res_m is not None else None
            (
                _tri_idx,
                valid_mask,
                _in_zone,
                eval_x,
                eval_y,
                bounds_wgs84,
                dx_ground,
                x_src,
                y_src,
            ) = build_mercator_grid_lookup(
                tri, bounds_src, crs_epsg, polygons=polygons, res_m=target_res_m
            )
            rain_bounds_wgs84 = bounds_wgs84
            grid_ny, grid_nx = valid_mask.shape
            print(
                f"[Python] Grille dashboard : {grid_nx}x{grid_ny} px "
                f"(res={dx_ground / grid_nx:.2f} m/px)",
                flush=True,
            )
            valid_tris = _tri_idx[valid_mask]
            n0, n1, n2, w0, w1, w2 = compute_barycentric_weights(
                header["x"], header["y"], ikle, valid_tris, eval_x, eval_y
            )

        oh_mask = build_oh_mask(eval_x, eval_y, oh_pts, oh_buf_m)
        clean_bottom_path = cfg.get("mnt_nat_file") or cfg.get("bottom_clean_file")
        free_surf_idx = try_match_variable_index(header["var_names"], ["FREE SURFACE", "SURFACE LIBRE"])
        bottom_idx = try_match_variable_index(header["var_names"], ["BOTTOM", "FOND"])
        depth_idx = try_match_variable_index(
            header["var_names"], ["WATER DEPTH", "HAUTEUR D'EAU", "HAUTEUR EAU"]
        )
        z_clean = None
        if clean_bottom_path and (free_surf_idx is not None or bottom_idx is not None):
            z_clean = sample_raster_at_points(clean_bottom_path, eval_x, eval_y)

        tpl_var_idx = {}
        needed_vars = []
        if z_clean is not None or np.any(oh_mask) or len(oh_pts) > 0:
            for vi in (free_surf_idx, bottom_idx, depth_idx):
                if vi is not None and vi not in needed_vars:
                    needed_vars.append(vi)
        if runoff_idx is not None and runoff_idx not in needed_vars:
            needed_vars.append(runoff_idx)

        templates_meta = {}
        webgl_palettes = {}
        for tpl_name, tpl_cfg in cfg["templates"].items():
            v_idx = match_variable_index(header["var_names"], tpl_cfg.get("dataset"))
            tpl_var_idx[tpl_name] = v_idx
            if v_idx not in needed_vars:
                needed_vars.append(v_idx)
            style_info = parse_qml_colormap(tpl_cfg["qml"])
            if mode_rendu == "webgl":
                pal = build_webgl_palette_rgba256(style_info)
                webgl_palettes[tpl_name] = pal["palette_rgba256"]
            else:
                pal = build_qml_palette(style_info)
            templates_meta[tpl_name] = {
                "title": pal["legend_title"],
                "dir": f"overlays/{tpl_name}",
                "legend": pal["legend"],
            }

        _, f0_vals = read_serafin_frame_at(fh, data_start, frame_bytes, header, 0, needed_vars)
        if bottom_idx is not None and bottom_idx in f0_vals:
            bot0 = (
                f0_vals[bottom_idx][orig_node_idx]
                if mode_rendu == "webgl"
                else interp_nodal(f0_vals[bottom_idx], n0, n1, n2, w0, w1, w2)
            )
        else:
            bot0 = None

        n_healed = 0
        if free_surf_idx is not None or bottom_idx is not None:
            if z_clean is not None or (bot0 is not None and len(oh_pts) > 0):
                z_clean, n_healed = heal_oh_z_clean(
                    z_clean, bot0, eval_x, eval_y, oh_pts, oh_buf_m
                )

        hole_mask = None
        if z_clean is not None and (free_surf_idx is not None or bottom_idx is not None):
            hole_mask = oh_mask.copy()
            if bot0 is not None:
                hole_mask |= np.isfinite(z_clean) & ((z_clean - bot0) > 2.0)
            n_oh_corr = int(np.sum(hole_mask & np.isfinite(z_clean)))
            src_lbl = os.path.basename(clean_bottom_path) if clean_bottom_path else "BOTTOM+rim"
            unit_lbl = "noeuds" if mode_rendu == "webgl" else "pixels"
            print(
                f"[Python] Anti-trous Etape 8 OH actif (HWH + HSF) : {n_oh_corr} {unit_lbl} corriges "
                f"(source={src_lbl}, rebouches_auto={n_healed})",
                flush=True,
            )
        else:
            missing_oh = []
            if not clean_bottom_path and len(oh_pts) == 0:
                missing_oh.append("bottom_clean/MNT/OuvHydrau")
            if free_surf_idx is None and bottom_idx is None:
                missing_oh.append("FREE SURFACE/BOTTOM dans .res")
            print(
                f"[Python] Anti-trous Etape 8 OH inactif (manque {', '.join(missing_oh) or 'variables'})",
                flush=True,
            )

        base_oh_arrays = {}
        if z_clean is None and np.any(oh_mask):
            for tpl_name, v_idx in tpl_var_idx.items():
                ds_low = (cfg["templates"][tpl_name].get("dataset") or "").lower()
                if (
                    "depth" in ds_low
                    or "hauteur" in ds_low
                    or "hwh" in tpl_name.lower()
                    or "flowrate" in ds_low
                    or "debit" in ds_low
                    or "hsf" in tpl_name.lower()
                ):
                    s0 = (
                        f0_vals[v_idx][orig_node_idx]
                        if mode_rendu == "webgl"
                        else interp_nodal(f0_vals[v_idx], n0, n1, n2, w0, w1, w2)
                    )
                    base_oh_arrays[f"base_oh_{tpl_name}"] = s0[oh_mask].copy()

        rain_layers_meta = {}
        valid_sub = None
        valid_tris_sub = None
        rain_cell_idx = None
        if (runoff_idx is not None or rain_data is not None) and valid_mask is not None:
            sub_step = 1 if mode_rendu == "webgl" else max(1, grid_ny // 260)
            tri_sub = _tri_idx[::sub_step, ::sub_step]
            valid_sub = valid_mask[::sub_step, ::sub_step]
            valid_tris_sub = tri_sub[valid_sub]
            if runoff_idx is not None:
                for rkey, rmode in (("ACC_RUNOFF", "acc"), ("RUNOFF", "runoff_step")):
                    rpal = build_mf_palette(rmode)
                    rain_layers_meta[rkey] = {
                        "title": rpal["legend_title"],
                        "dir": f"overlays/{rkey}",
                        "legend": rpal["legend"],
                    }
            if rain_data is not None:
                if rain_data.get("coords") is not None:
                    x_sub = x_src[::sub_step, ::sub_step]
                    y_sub = y_src[::sub_step, ::sub_step]
                    dx_r = x_sub[..., None] - rain_data["coords"][None, None, :, 0]
                    dy_r = y_sub[..., None] - rain_data["coords"][None, None, :, 1]
                    rain_cell_idx = np.argmin(dx_r * dx_r + dy_r * dy_r, axis=2)
                else:
                    rain_cell_idx = np.zeros(valid_sub.shape, dtype=np.int32)
                rpal = build_mf_palette("rain_inst")
                rain_layers_meta["PLUIE_BRUTE"] = {
                    "title": rpal["legend_title"],
                    "dir": "overlays/PLUIE_BRUTE",
                    "legend": rpal["legend"],
                }

        hyeto_dict = None
        net_t_h, net_int, net_cum = [], [], []
        if runoff_idx is not None:
            prev_acc, prev_t = None, None
            for k in range(n_frames):
                tk, kv = read_serafin_frame_at(fh, data_start, frame_bytes, header, k, [runoff_idx])
                acc_node = kv[runoff_idx] * 1000.0
                if prev_acc is None or prev_t is None:
                    step_node = np.zeros_like(acc_node)
                    dt_s = 900.0
                else:
                    step_node = np.maximum(0.0, acc_node - prev_acc)
                    dt_s = max(float(tk - prev_t), 1.0)
                prev_acc = acc_node.copy()
                prev_t = tk
                net_t_h.append(round(float(tk) / 3600.0, 4))
                net_int.append(round(float(np.mean(step_node)) * (3600.0 / dt_s), 3))
                net_cum.append(round(float(np.mean(acc_node)), 3))

        if rain_data is not None or net_t_h:
            hyeto_dict = {
                "raw_t_h": [round(float(x), 4) for x in (rain_data["t_sec"] / 3600.0)] if rain_data else [],
                "raw_int": (
                    [round(float(x), 3) for x in (rain_data["mean_raw_mm"] * (3600.0 / rain_data["dt_rain_sec"]))]
                    if rain_data
                    else []
                ),
                "raw_cum": [round(float(x), 3) for x in rain_data["cum_raw_mm"]] if rain_data else [],
                "net_t_h": net_t_h,
                "net_int": net_int,
                "net_cum": net_cum,
            }

    cache_path = os.path.join(out_dir, "_dash_static_cache.npz")
    save_kwargs = {"oh_mask": oh_mask}
    if mode_rendu == "webgl":
        save_kwargs["orig_node_idx"] = orig_node_idx
    else:
        save_kwargs["valid_mask"] = valid_mask
        save_kwargs["n0"] = n0
        save_kwargs["n1"] = n1
        save_kwargs["n2"] = n2
        save_kwargs["w0"] = w0
        save_kwargs["w1"] = w1
        save_kwargs["w2"] = w2
    if z_clean is not None:
        save_kwargs["z_clean"] = z_clean
    if hole_mask is not None:
        save_kwargs["hole_mask"] = hole_mask
    if valid_sub is not None:
        save_kwargs["ikle"] = ikle
        save_kwargs["valid_sub"] = valid_sub
        save_kwargs["valid_tris_sub"] = valid_tris_sub
    if rain_cell_idx is not None:
        save_kwargs["rain_cell_idx"] = rain_cell_idx
    save_kwargs.update(base_oh_arrays)
    np.savez(cache_path, **save_kwargs)

    meta = {
        "t0_iso": t0_dt.isoformat(),
        "free_surf_idx": free_surf_idx,
        "bottom_idx": bottom_idx,
        "depth_idx": depth_idx,
        "runoff_idx": runoff_idx,
        "needed_vars": needed_vars,
        "tpl_var_idx": tpl_var_idx,
        "has_z_clean": z_clean is not None,
        "has_hole_mask": hole_mask is not None,
        "has_subgrid": valid_sub is not None,
        "has_rain_cell": rain_cell_idx is not None,
        "has_rain_data": rain_data is not None,
        "base_oh_keys": [k.replace("base_oh_", "") for k in base_oh_arrays.keys()],
    }

    req_workers = cfg.get("n_workers")
    if req_workers is None:
        n_workers = min(max(1, (os.cpu_count() or 2) - 1), 6, max(1, n_frames))
    else:
        n_workers = max(1, min(int(req_workers), max(1, n_frames)))

    worker_fn = _export_webgl_chunk_worker if mode_rendu == "webgl" else _export_chunk_worker
    frames_meta = []
    webgl_frames_b64 = {k: [] for k in templates_meta}
    try:
        if n_workers <= 1 or n_frames <= 4:
            res_list = [
                worker_fn(
                    {"cfg": cfg, "cache_path": cache_path, "start_idx": 0, "end_idx": n_frames, "meta": meta}
                )
            ]
        else:
            chunk = int(math.ceil(n_frames / float(n_workers)))
            tasks = [
                {
                    "cfg": cfg,
                    "cache_path": cache_path,
                    "start_idx": s,
                    "end_idx": min(s + chunk, n_frames),
                    "meta": meta,
                }
                for s in range(0, n_frames, chunk)
            ]
            with ProcessPoolExecutor(max_workers=n_workers) as pool:
                res_list = list(pool.map(worker_fn, tasks))

        for part in res_list:
            if mode_rendu == "webgl":
                frames_meta.extend(part["frames_meta"])
                for k in webgl_frames_b64:
                    webgl_frames_b64[k].extend(part["frames_b64"].get(k, []))
            else:
                frames_meta.extend(part)
    finally:
        if os.path.exists(cache_path):
            os.remove(cache_path)

    webgl_data = None
    if mode_rendu == "webgl":
        webgl_data = {
            "n_nodes": webgl_geom["n_nodes"],
            "n_tris": webgl_geom["n_tris"],
            "merc_bounds": webgl_geom["merc_bounds"],
            "pos_b64": webgl_geom["pos_b64"],
            "idx_b64": webgl_geom["idx_b64"],
            "palettes": webgl_palettes,
            "frames": webgl_frames_b64,
        }

    t0_utc_sec = _dt_to_utc_epoch(t0_dt)
    t_end_utc_sec = (
        t0_utc_sec + int(round(frames_meta[-1]["t_sec"]))
        if (t0_utc_sec is not None and frames_meta)
        else t0_utc_sec
    )
    radar_buf_km = float(cfg.get("radar_buffer_km", 50.0) or 50.0)
    radar_ext_data = None
    if cfg.get("radar_ext_path"):
        radar_ext_data = prepare_external_radar(
            radar_path=cfg.get("radar_ext_path"),
            basin_bounds_crs=bounds_src,
            crs_epsg=crs_epsg,
            buffer_km=radar_buf_km,
            t0_utc_sec=t0_utc_sec,
            t_end_utc_sec=t_end_utc_sec,
            out_dir=out_dir,
            palette_mode=cfg.get("radar_palette") or "intensite_mmh",
        )
        if radar_ext_data:
            print(
                f"[Python] Radar etendu (+{radar_buf_km:.0f} km) : {len(radar_ext_data['frames'])} pas",
                flush=True,
            )

    all_pluvio_sources = list(cfg.get("pluvios_sources") or [])
    cache_dir = cfg.get("meteo_cache_dir") or os.path.join(out_dir, "_Cache_Meteo")
    if cfg.get("auto_download_mf_6min", True):
        all_pluvio_sources.extend(
            auto_download_mf_6min(
                basin_bounds_crs=bounds_src,
                crs_epsg=crs_epsg,
                t0_utc_sec=t0_utc_sec,
                t_end_utc_sec=t_end_utc_sec,
                cache_dir=cache_dir,
                buffer_km=radar_buf_km,
            )
        )
    if cfg.get("infoclimat_api_key"):
        all_pluvio_sources.extend(
            auto_download_infoclimat_stations(
                basin_bounds_crs=bounds_src,
                crs_epsg=crs_epsg,
                t0_utc_sec=t0_utc_sec,
                t_end_utc_sec=t_end_utc_sec,
                api_key=cfg.get("infoclimat_api_key"),
                cache_dir=cache_dir,
                buffer_km=radar_buf_km,
            )
        )

    gauges_data = None
    if all_pluvio_sources:
        gauges_data = prepare_rain_gauges(
            pluvio_sources=all_pluvio_sources,
            basin_bounds_crs=bounds_src,
            crs_epsg=crs_epsg,
            buffer_km=radar_buf_km,
            t0_utc_sec=t0_utc_sec,
            t_end_utc_sec=t_end_utc_sec,
            out_dir=out_dir,
        )
        if gauges_data:
            print(
                f"[Python] Pluviometres : {len(gauges_data['stations'])} stations, "
                f"{len(gauges_data['records'])} pas (QC Netatmo rejetes={gauges_data['n_netatmo_filtered']})",
                flush=True,
            )

    html_path, _ = write_dashboard_files(
        out_dir=out_dir,
        titre_evt=cfg.get("titre_evt", ""),
        fps_defaut=int(cfg.get("fps_defaut", 5)),
        bounds_wgs84=bounds_wgs84,
        polygons=polygons,
        crs_epsg=crs_epsg,
        frames_meta=frames_meta,
        templates_meta=templates_meta,
        temporal_layers=temporal_layers,
        hyeto_dict=hyeto_dict,
        logo_file=cfg.get("logo_file"),
        logo_files=cfg.get("logo_files"),
        standalone_html=bool(cfg.get("standalone_html", True)),
        rain_layers_meta=rain_layers_meta,
        render_mode=mode_rendu,
        webgl_data=webgl_data,
        rain_bounds_wgs84=rain_bounds_wgs84,
        t0_utc_sec=t0_utc_sec,
        radar_ext_data=radar_ext_data,
        gauges_data=gauges_data,
        ffmpeg_exe=cfg.get("ffmpeg_exe"),
    )
    print(f"[Python] Dashboard ({mode_rendu}) genere : {html_path} ({len(frames_meta)} pas)", flush=True)
    print(f"[Python] Lanceur local (export video direct dans le dossier) : {os.path.join(out_dir, 'ouvrir_dashboard.bat')}", flush=True)


if __name__ == "__main__":
    main()
