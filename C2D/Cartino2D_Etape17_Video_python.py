"""Pure-Python (no-QGIS) headless frame renderer for Cartino2D Etape 17."""

import json
import os
import struct
import sys
import xml.etree.ElementTree as ET
from datetime import datetime, timedelta

import matplotlib
matplotlib.use("Agg")
import matplotlib.colors as mcolors
import matplotlib.patches as mpatches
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
    """Parse QGIS .qml colorrampshader into transparent-under cmap, norm, and legend."""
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
    transparent_vals = [it["value"] for it in items if it["alpha"] == 0]
    min_visible = max(transparent_vals) if transparent_vals else 0.0

    visible_items = [it for it in items if it["alpha"] > 0]
    if not visible_items:
        raise ValueError(f"Aucune classe visible (alpha > 0) dans : {qml_path}")

    legend_title = items[0]["label"] if items[0]["alpha"] == 0 else os.path.basename(qml_path)

    # In QGIS discrete colorrampshader, each item value is the upper bound of its bin
    bounds = [min_visible] + [it["value"] for it in visible_items]
    colors = [it["rgba"] for it in visible_items]

    # Ensure strictly increasing bounds
    clean_bounds = [bounds[0]]
    clean_colors = []
    for i in range(1, len(bounds)):
        if bounds[i] > clean_bounds[-1]:
            clean_bounds.append(bounds[i])
            clean_colors.append(colors[i - 1])

    cmap = mcolors.ListedColormap(clean_colors)
    cmap.set_under((0.0, 0.0, 0.0, 0.0))
    cmap.set_over(clean_colors[-1])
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

        loaded.append(
            {
                "nom": entry.get("nom") or os.path.basename(path),
                "xs": np.array(xs, dtype=np.float64),
                "ys": np.array(ys, dtype=np.float64),
                "dts": dts,
                "mode": entry.get("mode", "cumulatif"),
                "fenetre_sec": float(entry.get("fenetre_min", 15)) * 60.0,
            }
        )
    return loaded


def filter_layer_points(layer_item, current_dt):
    """Return (N, 2) array of (x, y) points visible at current_dt."""
    dts = layer_item["dts"]
    if not dts:
        return np.empty((0, 2), dtype=np.float64)
    if layer_item["mode"] == "cumulatif":
        mask = np.array([dt <= current_dt for dt in dts], dtype=bool)
    elif layer_item["mode"] == "fenetre":
        half = layer_item["fenetre_sec"]
        mask = np.array(
            [abs((dt - current_dt).total_seconds()) <= half for dt in dts],
            dtype=bool,
        )
    else:
        raise ValueError(f"Mode temporel inconnu : {layer_item['mode']}")
    if not np.any(mask):
        return np.empty((0, 2), dtype=np.float64)
    return np.column_stack((layer_item["xs"][mask], layer_item["ys"][mask]))


def build_grid_lookup(tri, bounds, max_dim=1200):
    """Precompute pixel-to-triangle index lookup once for fast imshow rendering."""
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
    trifinder = tri.get_trifinder()
    tri_idx = trifinder(xx, yy)
    return tri_idx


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


def init_template_canvas(bounds, grid_shape, style_info, temporal_layers, titre_evt, dpi):
    """Create a persistent matplotlib figure and artists for fast per-frame updates."""
    xmin, xmax, ymin, ymax = bounds
    fig, ax = plt.subplots(figsize=(10.5, 7.5), dpi=int(dpi))
    fig.patch.set_facecolor("white")
    ax.set_facecolor("#f7f7f7")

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

    palette_pts = ["#d62728", "#1f77b4", "#ff7f0e", "#2ca02c"]
    scatters = []
    layer_handles = []
    for l_idx, l_item in enumerate(temporal_layers):
        col = palette_pts[l_idx % len(palette_pts)]
        sc = ax.scatter(
            [],
            [],
            s=40,
            c=col,
            edgecolors="white",
            linewidths=0.8,
            zorder=6,
        )
        scatters.append(sc)
        layer_handles.append(
            plt.Line2D(
                [0],
                [0],
                marker="o",
                color="w",
                label=l_item["nom"],
                markerfacecolor=col,
                markeredgecolor="white",
                markersize=7,
            )
        )

    ax.set_xlim(xmin, xmax)
    ax.set_ylim(ymin, ymax)
    ax.set_aspect("equal", adjustable="box")
    ax.set_xticks([])
    ax.set_yticks([])

    if titre_evt:
        fig.suptitle(titre_evt, fontsize=13, fontweight="bold", y=0.97)
    time_text = ax.set_title("", loc="right", fontsize=11, fontweight="bold", color="#222222", pad=6)

    draw_scale_bar(ax, xmin, xmax, ymin, ymax)

    handles = []
    legend_title = None
    if style_info is not None:
        legend_title = style_info["legend_title"]
        for rgba, lbl in style_info["legend_entries"]:
            handles.append(mpatches.Patch(facecolor=rgba, edgecolor="#555555", label=lbl))
    handles.extend(layer_handles)

    if handles:
        ax.legend(
            handles=handles,
            title=legend_title,
            loc="upper left",
            bbox_to_anchor=(1.01, 1.0),
            frameon=True,
            facecolor="white",
            framealpha=0.95,
            fontsize=8,
            title_fontsize=9,
        )

    fig.subplots_adjust(left=0.03, right=0.78, top=0.90, bottom=0.04)
    return fig, im, scatters, time_text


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
        bounds = (
            float(header["x"].min()),
            float(header["x"].max()),
            float(header["y"].min()),
            float(header["y"].max()),
        )
        tri_idx = build_grid_lookup(tri, bounds, max_dim=1200)
        valid_mask = tri_idx >= 0
        valid_tris = tri_idx[valid_mask]

        tpl_specs = {}
        needed_vars = []
        for tpl_name, tpl_cfg in cfg["templates"].items():
            v_idx = match_variable_index(header["var_names"], tpl_cfg.get("dataset"))
            qml_path = tpl_cfg.get("qml")
            style_info = parse_qml_colormap(qml_path) if qml_path else None
            frames_dir = os.path.join(out_dir, f"frames_{tpl_name}")
            os.makedirs(frames_dir, exist_ok=True)
            fig, im, scatters, time_text = init_template_canvas(
                bounds=bounds,
                grid_shape=tri_idx.shape,
                style_info=style_info,
                temporal_layers=temporal_layers,
                titre_evt=titre_evt,
                dpi=dpi,
            )
            print(
                f"[Python] Template '{tpl_name}' -> variable '{header['var_names'][v_idx]}'",
                flush=True,
            )
            tpl_specs[tpl_name] = {
                "var_idx": v_idx,
                "min_visible": style_info["min_visible"] if style_info else -np.inf,
                "frames_dir": frames_dir,
                "fig": fig,
                "im": im,
                "scatters": scatters,
                "time_text": time_text,
            }
            needed_vars.append(v_idx)

        try:
            for idx, (t_sec, vals_by_var) in enumerate(
                iter_serafin_frames(fh, header, needed_vars, max_frames=max_frames),
                start=1,
            ):
                current_dt = t0_dt + timedelta(seconds=t_sec)
                dt_str = current_dt.strftime("%d/%m/%Y %H:%M")
                pts_by_layer = [
                    filter_layer_points(l_item, current_dt)
                    for l_item in temporal_layers
                ]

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
                    sampled = np.where(sampled <= spec["min_visible"], np.nan, sampled)
                    grid[valid_mask] = sampled

                    spec["im"].set_data(grid)
                    for sc, pts in zip(spec["scatters"], pts_by_layer):
                        sc.set_offsets(pts)
                    spec["time_text"].set_text(dt_str)

                    out_png = os.path.join(spec["frames_dir"], f"frame_{idx:05d}.png")
                    spec["fig"].savefig(out_png, dpi=dpi)

                if idx % 10 == 0 or (max_frames and idx == int(max_frames)):
                    print(f"[Python] Frame {idx} ({dt_str})", flush=True)
        finally:
            for spec in tpl_specs.values():
                plt.close(spec["fig"])


if __name__ == "__main__":
    main()
