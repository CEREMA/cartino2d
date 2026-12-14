"""Headless PyQGIS frame renderer for Cartino2D Etape 17 (Telemac .res + temporal layers)."""

import json
import os
import sys
from datetime import datetime, timedelta

from qgis.core import (
    QgsApplication,
    QgsDateTimeRange,
    QgsLayoutExporter,
    QgsLayoutItemLabel,
    QgsLayoutItemMap,
    QgsMeshDatasetIndex,
    QgsMeshLayer,
    QgsPrintLayout,
    QgsProject,
    QgsReadWriteContext,
    QgsVectorLayer,
)
from qgis.PyQt.QtCore import QDate, QDateTime, QTime
from qgis.PyQt.QtXml import QDomDocument


DATE_FORMATS = ("%Y-%m-%d", "%d/%m/%Y", "%d-%m-%Y", "%Y/%m/%d")
TIME_FORMATS = ("%H:%M:%S", "%H:%M", "%Hh%M", "%Hh%M:%S")
DATETIME_FORMATS = [
    f"{df} {tf}" for df in DATE_FORMATS for tf in TIME_FORMATS
] + [
    "%Y-%m-%dT%H:%M:%S",
    "%Y-%m-%dT%H:%M",
]


def qt_to_str(val):
    """Convert a QGIS attribute value (QDate/QDateTime/QTime/str/None) to stripped string."""
    if val is None:
        return ""
    if isinstance(val, QDateTime):
        return val.toString("yyyy-MM-dd HH:mm:ss") if val.isValid() else ""
    if isinstance(val, QDate):
        return val.toString("yyyy-MM-dd") if val.isValid() else ""
    if isinstance(val, QTime):
        return val.toString("HH:mm:ss") if val.isValid() else ""
    s = str(val).strip()
    return "" if s.upper() in ("NULL", "NONE", "NAN") else s


def parse_datetime_value(date_val, heure_val=None, format_dt=None):
    """Parse date (+ optional time) into a Python datetime using explicit or auto-detected format."""
    if isinstance(date_val, QDateTime) and heure_val is None and date_val.isValid():
        return date_val.toPyDateTime().replace(tzinfo=None)

    d_str = qt_to_str(date_val)
    h_str = qt_to_str(heure_val) if heure_val is not None else ""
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


def parse_t0(mesh_layer, t0_override):
    """Return reference T0 as a naive Python datetime."""
    if t0_override:
        return parse_datetime_value(t0_override)
    ref_qdt = mesh_layer.temporalProperties().referenceTime()
    if ref_qdt and ref_qdt.isValid():
        return ref_qdt.toPyDateTime().replace(tzinfo=None)
    return datetime(1970, 1, 1, 0, 0, 0)


def extract_mesh_timesteps(mesh_layer, t0_dt):
    """Extract sorted list of (relative_hours, datetime) tuples from a QgsMeshLayer."""
    dp = mesh_layer.dataProvider()
    n_groups = dp.datasetGroupCount()
    if n_groups == 0:
        raise RuntimeError("Aucun groupe de donnees dans le fichier .res.")

    # Prefer a non-static group (more than 1 timestep) if available
    target_group = 0
    for grp in range(n_groups):
        if dp.datasetCount(grp) > 1:
            target_group = grp
            break

    n_steps = dp.datasetCount(target_group)
    steps = []
    for i in range(n_steps):
        meta = dp.datasetMetadata(QgsMeshDatasetIndex(target_group, i))
        rel_hours = float(meta.time())
        steps.append((rel_hours, t0_dt + timedelta(hours=rel_hours)))
    return steps


def find_dataset_group_index(mesh_layer, dataset_name):
    """Find dataset group index matching dataset_name (case-insensitive)."""
    if not dataset_name:
        return None
    dp = mesh_layer.dataProvider()
    target = dataset_name.strip().lower()
    for grp in range(dp.datasetGroupCount()):
        name = dp.datasetGroupMetadata(grp).name().strip().lower()
        if name == target or target in name:
            return grp
    return None


def load_temporal_layers(project, layers_cfg):
    """Load temporal vector layers and precompute (fid, datetime) records."""
    loaded = []
    for entry in layers_cfg or []:
        path = entry["path"]
        nom = entry.get("nom") or os.path.basename(path)
        vlayer = QgsVectorLayer(path, nom, "ogr")
        if not vlayer.isValid():
            raise RuntimeError(f"Couche vectorielle invalide : {path}")
        if entry.get("qml"):
            vlayer.loadNamedStyle(entry["qml"])

        col_date = entry["col_date"]
        col_heure = entry.get("col_heure")
        fmt = entry.get("format_dt")
        records = []
        for feat in vlayer.getFeatures():
            d_val = feat[col_date]
            h_val = feat[col_heure] if col_heure else None
            dt = parse_datetime_value(d_val, h_val, fmt)
            if dt is not None:
                records.append((feat.id(), dt))

        project.addMapLayer(vlayer)
        loaded.append(
            {
                "layer": vlayer,
                "records": records,
                "mode": entry.get("mode", "cumulatif"),
                "fenetre_sec": float(entry.get("fenetre_min", 15)) * 60.0,
            }
        )
    return loaded


def update_temporal_subsets(temporal_layers, current_dt):
    """Filter temporal vector layers for the current timestamp using FID subset strings."""
    for item in temporal_layers:
        mode = item["mode"]
        if mode == "cumulatif":
            fids = [fid for fid, dt in item["records"] if dt <= current_dt]
        elif mode == "fenetre":
            half = item["fenetre_sec"]
            fids = [
                fid
                for fid, dt in item["records"]
                if abs((dt - current_dt).total_seconds()) <= half
            ]
        else:
            raise ValueError(f"Mode temporel inconnu : {mode}")

        subset = f"FID IN ({','.join(str(f) for f in fids)})" if fids else "1 = 0"
        item["layer"].setSubsetString(subset)


def load_layout_from_qpt(project, qpt_path, titre_evt):
    """Load a .qpt template into a QgsPrintLayout and locate map & time labels."""
    if not os.path.exists(qpt_path):
        raise FileNotFoundError(f"Template .qpt introuvable : {qpt_path}")

    with open(qpt_path, "r", encoding="utf-8") as fh:
        xml_content = fh.read()

    doc = QDomDocument()
    doc.setContent(xml_content)

    layout = QgsPrintLayout(project)
    layout.initializeDefaults()
    ok, _ = layout.loadFromTemplate(doc, QgsReadWriteContext())
    if not ok:
        raise RuntimeError(f"Echec chargement template .qpt : {qpt_path}")

    titre_item = layout.itemById("titre a modifier")
    if isinstance(titre_item, QgsLayoutItemLabel) and titre_evt:
        titre_item.setText(titre_evt)

    map_item = layout.itemById("carte")
    if not isinstance(map_item, QgsLayoutItemMap):
        map_item = next(
            (it for it in layout.items() if isinstance(it, QgsLayoutItemMap)), None
        )
    if map_item is None:
        raise RuntimeError(f"Aucun item carte trouve dans {qpt_path}")

    time_item = layout.itemById("time")
    if not isinstance(time_item, QgsLayoutItemLabel):
        time_item = None

    return layout, map_item, time_item


def to_qdatetime(dt):
    """Convert naive Python datetime to QDateTime."""
    return QDateTime(
        QDate(dt.year, dt.month, dt.day),
        QTime(dt.hour, dt.minute, dt.second),
    )


def render_template(
    project,
    mesh_layer,
    temporal_layers,
    tpl_name,
    tpl_cfg,
    timesteps,
    out_dir,
    titre_evt,
    dpi,
):
    """Render all frames for a single template."""
    if tpl_cfg.get("qml"):
        mesh_layer.loadNamedStyle(tpl_cfg["qml"])

    grp_idx = find_dataset_group_index(mesh_layer, tpl_cfg.get("dataset"))
    if grp_idx is not None:
        rs = mesh_layer.rendererSettings()
        rs.setActiveScalarDatasetGroup(grp_idx)
        mesh_layer.setRendererSettings(rs)

    layout, map_item, time_item = load_layout_from_qpt(
        project, tpl_cfg["qpt"], titre_evt
    )

    frames_dir = os.path.join(out_dir, f"frames_{tpl_name}")
    os.makedirs(frames_dir, exist_ok=True)

    exporter = QgsLayoutExporter(layout)
    img_settings = QgsLayoutExporter.ImageExportSettings()
    img_settings.dpi = int(dpi)

    n_total = len(timesteps)
    for idx, (_, dt) in enumerate(timesteps, start=1):
        dt_end = dt + timedelta(seconds=1)
        qdt_range = QgsDateTimeRange(to_qdatetime(dt), to_qdatetime(dt_end))
        if hasattr(map_item, "setEnableTemporalRange"):
            map_item.setEnableTemporalRange(True)
        map_item.setTemporalRange(qdt_range)

        update_temporal_subsets(temporal_layers, dt)

        if time_item is not None:
            time_item.setText(dt.strftime("%d/%m/%Y %H:%M"))

        map_item.invalidateCache()
        layout.refresh()

        out_png = os.path.join(frames_dir, f"frame_{idx:05d}.png")
        res = exporter.exportToImage(out_png, img_settings)
        if res != QgsLayoutExporter.Success:
            raise RuntimeError(f"Erreur export image {out_png} (code {res})")

        if idx % 10 == 0 or idx == n_total:
            print(f"[{tpl_name}] Frame {idx}/{n_total} -> {out_png}", flush=True)


def main():
    if len(sys.argv) < 2:
        raise SystemExit("Usage: Cartino2D_Etape17_Video_pyqgis.py <config_video.json>")

    with open(sys.argv[1], "r", encoding="utf-8") as fh:
        cfg = json.load(fh)

    qgs = QgsApplication([], False)
    qgs.initQgis()
    try:
        project = QgsProject.instance()

        mesh_layer = QgsMeshLayer(cfg["res_file"], "telemac", "mdal")
        if not mesh_layer.isValid():
            raise RuntimeError(f"Fichier .res invalide : {cfg['res_file']}")
        project.addMapLayer(mesh_layer)

        t0_dt = parse_t0(mesh_layer, cfg.get("t0_override"))
        timesteps = extract_mesh_timesteps(mesh_layer, t0_dt)
        max_frames = cfg.get("max_frames")
        if max_frames:
            timesteps = timesteps[: int(max_frames)]

        temporal_layers = load_temporal_layers(project, cfg.get("couches_temporelles"))

        for tpl_name, tpl_cfg in cfg["templates"].items():
            render_template(
                project=project,
                mesh_layer=mesh_layer,
                temporal_layers=temporal_layers,
                tpl_name=tpl_name,
                tpl_cfg=tpl_cfg,
                timesteps=timesteps,
                out_dir=cfg["out_dir"],
                titre_evt=cfg.get("titre_evt", ""),
                dpi=cfg.get("dpi", 150),
            )
    finally:
        qgs.exitQgis()


if __name__ == "__main__":
    main()
