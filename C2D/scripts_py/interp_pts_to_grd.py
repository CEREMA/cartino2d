#!/usr/bin/env python3
"""Cartino2D : Interpole un nuage de points XYZ (CSV) ou un GeoTIFF sur les nœuds d'un maillage .grd par IDW."""

import argparse
import os
import sys
import numpy as np
from scipy import spatial

try:
    from PIL import Image
    Image.MAX_IMAGE_PIXELS = None
except ImportError:
    Image = None

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from mesh_utils import read_grd, write_grd


_CUDA_IDW_KERNEL = r'''
extern "C" __global__
void idw_knn_f64(
    const int n_mesh,
    const double* __restrict__ mx,
    const double* __restrict__ my,
    const int n_src,
    const double* __restrict__ sx,
    const double* __restrict__ sy,
    const double* __restrict__ sz,
    const int k,
    double* __restrict__ out_z
) {
    int i = blockDim.x * blockIdx.x + threadIdx.x;
    if (i >= n_mesh) return;

    double qx = mx[i] + (k == 1 ? 1.0e-4 : 0.0);
    double qy = my[i] + (k == 1 ? 2.0e-4 : 0.0);

    if (k == 1) {
        double d2_min = 1.0e300;
        int best = 0;
        for (int j = 0; j < n_src; ++j) {
            double dx = sx[j] - qx;
            double dy = sy[j] - qy;
            double d2 = dx * dx + dy * dy;
            if (d2 < d2_min) {
                d2_min = d2;
                best = j;
            }
        }
        out_z[i] = sz[best];
        return;
    }

    double top_d2[10];
    double top_z[10];
    for (int m = 0; m < k; ++m) {
        top_d2[m] = 1.0e300;
        top_z[m] = 0.0;
    }

    for (int j = 0; j < n_src; ++j) {
        double dx = sx[j] - qx;
        double dy = sy[j] - qy;
        double d2 = dx * dx + dy * dy;
        if (d2 < top_d2[k - 1]) {
            int pos = k - 1;
            while (pos > 0 && d2 < top_d2[pos - 1]) {
                top_d2[pos] = top_d2[pos - 1];
                top_z[pos] = top_z[pos - 1];
                --pos;
            }
            top_d2[pos] = d2;
            top_z[pos] = sz[j];
        }
    }

    double w_sum = 0.0;
    double wz_sum = 0.0;
    for (int m = 0; m < k; ++m) {
        double d2_eff = top_d2[m] > 1.0e-12 ? top_d2[m] : 1.0e-12;
        double w = 1.0 / d2_eff;
        w_sum += w;
        wz_sum += w * top_z[m];
    }
    out_z[i] = wz_sum / w_sum;
}
'''


def _interp_gpu(pts_data, m_x, m_y, neighbours):
    import glob
    for d in glob.glob(os.path.join(sys.prefix, "Lib", "site-packages", "nvidia", "*", "bin")):
        if os.path.isdir(d):
            os.environ["PATH"] = d + os.pathsep + os.environ.get("PATH", "")
            if hasattr(os, "add_dll_directory"):
                os.add_dll_directory(d)
    import cupy as cp
    if cp.cuda.runtime.getDeviceCount() < 1:
        raise RuntimeError("No CUDA device")
    d_sx = cp.asarray(np.ascontiguousarray(pts_data[:, 0], dtype=np.float64))
    d_sy = cp.asarray(np.ascontiguousarray(pts_data[:, 1], dtype=np.float64))
    d_sz = cp.asarray(np.ascontiguousarray(pts_data[:, 2], dtype=np.float64))
    d_mx = cp.asarray(np.ascontiguousarray(m_x, dtype=np.float64))
    d_my = cp.asarray(np.ascontiguousarray(m_y, dtype=np.float64))
    n_mesh = int(len(m_x))
    n_src = int(len(pts_data))
    d_out = cp.empty(n_mesh, dtype=cp.float64)

    kernel = cp.RawKernel(_CUDA_IDW_KERNEL, "idw_knn_f64")
    threads = 256
    blocks = (n_mesh + threads - 1) // threads
    kernel((blocks,), (threads,), (n_mesh, d_mx, d_my, n_src, d_sx, d_sy, d_sz, int(neighbours), d_out))
    cp.cuda.Stream.null.synchronize()
    return cp.asnumpy(d_out)


def _interp_points_array(pts_data, m_x, m_y, neighbours, use_gpu=True):
    """Interpole un nuage (N, 3) sur (m_x, m_y) via GPU CuPy ou CPU cKDTree."""
    m_z = None
    if use_gpu:
        try:
            m_z = _interp_gpu(pts_data, m_x, m_y, neighbours)
        except Exception:
            m_z = None

    if m_z is None:
        tree = spatial.cKDTree(pts_data[:, :2])
        src_z = pts_data[:, 2]
        if neighbours == 1:
            _, idx = tree.query(np.column_stack((m_x + 1.0e-4, m_y + 2.0e-4)), k=1)
            m_z = src_z[idx]
        else:
            d, idx = tree.query(np.column_stack((m_x, m_y)), k=neighbours)
            d = np.maximum(d, 1.0e-6)
            inv_d2 = 1.0 / (d ** 2)
            weights = inv_d2 / np.sum(inv_d2, axis=1, keepdims=True)
            m_z = np.sum(weights * src_z[idx], axis=1)
    return m_z


def _read_geotiff_tags_pil(tif_path):
    """Extrait (dx, dy, x_ul, y_ul, nodata) depuis les tags GeoTIFF via PIL."""
    with Image.open(tif_path) as im:
        tags = im.tag_v2
        scale = tags.get(33550)   # ModelPixelScaleTag (dx, dy, dz)
        tie = tags.get(33922)     # ModelTiepointTag (i, j, k, x, y, z)
        nodata_raw = tags.get(42113)  # GDAL_NODATA
        if scale is None or tie is None:
            raise ValueError(f"Tags GeoTIFF manquants dans {tif_path}")
        dx = float(scale[0])
        dy = float(scale[1])
        x_ul = float(tie[3]) - float(tie[0]) * dx
        y_ul = float(tie[4]) + float(tie[1]) * dy
        nodata = None
        if nodata_raw is not None:
            s = str(nodata_raw).strip().rstrip("\x00")
            if s:
                nodata = float(s)
    return dx, dy, x_ul, y_ul, nodata


def _read_geotiff(tif_path):
    """Lit un GeoTIFF 2D (y compris sparse/LZW) via rasterio, GDAL, tifffile ou PIL."""
    # 1. rasterio (gere nativement sparse, LZW, BigTIFF, tuiles)
    try:
        import rasterio
        with rasterio.open(tif_path) as ds:
            arr = ds.read(1).astype(np.float64)
            tr = ds.transform
            x_ul = float(tr.c)
            y_ul = float(tr.f)
            dx = float(tr.a)
            dy = float(-tr.e)
            nodata = float(ds.nodata) if ds.nodata is not None else None
        return arr, x_ul, y_ul, dx, dy, nodata
    except ImportError:
        pass

    # 2. osgeo.gdal
    try:
        from osgeo import gdal
        ds = gdal.Open(tif_path, gdal.GA_ReadOnly)
        if ds is not None:
            try:
                band = ds.GetRasterBand(1)
                arr = band.ReadAsArray().astype(np.float64)
                gt = ds.GetGeoTransform()
                x_ul = float(gt[0])
                y_ul = float(gt[3])
                dx = float(gt[1])
                dy = float(-gt[5])
                nd = band.GetNoDataValue()
                nodata = float(nd) if nd is not None else None
                return arr, x_ul, y_ul, dx, dy, nodata
            finally:
                ds = None
    except ImportError:
        pass

    # 3. tifffile + tags GeoTIFF
    try:
        import tifffile
        with tifffile.TiffFile(tif_path) as tf:
            arr = tf.asarray().astype(np.float64)
            if arr.ndim == 3:
                arr = arr[0]
            page = tf.pages[0]
            tags = page.tags
            scale = tags["ModelPixelScaleTag"].value
            tie = tags["ModelTiepointTag"].value
            dx = float(scale[0])
            dy = float(scale[1])
            x_ul = float(tie[3]) - float(tie[0]) * dx
            y_ul = float(tie[4]) + float(tie[1]) * dy
            nodata = None
            if "GDAL_NODATA" in tags:
                s = str(tags["GDAL_NODATA"].value).strip().rstrip("\x00")
                if s:
                    nodata = float(s)
        return arr, x_ul, y_ul, dx, dy, nodata
    except ImportError:
        pass

    # 4. PIL (repli final pour TIFF simples non-sparse)
    if Image is None:
        raise ImportError("Aucun lecteur GeoTIFF disponible (rasterio, gdal, tifffile ou PIL).")
    dx, dy, x_ul, y_ul, nodata = _read_geotiff_tags_pil(tif_path)
    with Image.open(tif_path) as im:
        arr = np.asarray(im, dtype=np.float64)
    return arr, x_ul, y_ul, dx, dy, nodata


def _interp_tif(tif_path, m_x, m_y, neighbours, use_gpu=True):
    """Interpolation directe sur grille régulière GeoTIFF, avec repli sur pixels valides pour les bords NoData."""
    arr, x_ul, y_ul, dx, dy, nodata = _read_geotiff(tif_path)
    nrows, ncols = arr.shape
    valid = np.isfinite(arr)
    if nodata is not None:
        valid &= (arr != nodata)

    m_z = np.empty(len(m_x), dtype=np.float64)
    unresolved = np.ones(len(m_x), dtype=bool)

    if neighbours == 1:
        c = np.floor((m_x + 1.0e-4 - x_ul) / dx).astype(np.int64)
        r = np.floor((y_ul - (m_y + 2.0e-4)) / dy).astype(np.int64)
        in_bounds = (r >= 0) & (r < nrows) & (c >= 0) & (c < ncols)
        ok = np.zeros(len(m_x), dtype=bool)
        ok[in_bounds] = valid[r[in_bounds], c[in_bounds]]
        m_z[ok] = arr[r[ok], c[ok]]
        unresolved = ~ok
    else:
        win = 4
        c0 = np.floor((m_x - x_ul) / dx).astype(np.int64)
        r0 = np.floor((y_ul - m_y) / dy).astype(np.int64)
        in_inner = (r0 >= win) & (r0 < nrows - win) & (c0 >= win) & (c0 < ncols - win)
        if np.any(in_inner):
            idx_inner = np.where(in_inner)[0]
            dr = np.arange(-win, win + 1, dtype=np.int64)
            dc = np.arange(-win, win + 1, dtype=np.int64)
            rr = r0[idx_inner, None, None] + dr[None, :, None]
            cc = c0[idx_inner, None, None] + dc[None, None, :]
            v_win = valid[rr, cc].reshape(len(idx_inner), -1)
            z_win = arr[rr, cc].reshape(len(idx_inner), -1)
            xc_win = (x_ul + (cc + 0.5) * dx).reshape(len(idx_inner), -1)
            yc_win = (y_ul - (rr + 0.5) * dy).reshape(len(idx_inner), -1)
            d2 = (xc_win - m_x[idx_inner, None]) ** 2 + (yc_win - m_y[idx_inner, None]) ** 2
            d2[~v_win] = np.inf
            has_k = np.sum(v_win, axis=1) >= neighbours
            if np.any(has_k):
                sub_d2 = d2[has_k]
                sub_z = z_win[has_k]
                part = np.argpartition(sub_d2, neighbours - 1, axis=1)[:, :neighbours]
                rows_p = np.arange(len(part))[:, None]
                sel_d = np.sqrt(np.maximum(sub_d2[rows_p, part], 1.0e-12))
                sel_z = sub_z[rows_p, part]
                inv_d2 = 1.0 / (sel_d ** 2)
                w = inv_d2 / np.sum(inv_d2, axis=1, keepdims=True)
                ok_idx = idx_inner[has_k]
                m_z[ok_idx] = np.sum(w * sel_z, axis=1)
                unresolved[ok_idx] = False

    if np.any(unresolved):
        vr, vc = np.nonzero(valid)
        if len(vr) == 0:
            raise ValueError(f"Aucun pixel valide dans {tif_path}")
        pts_valid = np.column_stack((
            x_ul + (vc + 0.5) * dx,
            y_ul - (vr + 0.5) * dy,
            arr[vr, vc],
        ))
        m_z[unresolved] = _interp_points_array(
            pts_valid, m_x[unresolved], m_y[unresolved], neighbours, use_gpu=use_gpu
        )
    return m_z


def main():
    parser = argparse.ArgumentParser(description="Interpole un CSV XYZ ou un GeoTIFF sur un maillage ADCIRC .grd")
    parser.add_argument("-p", "--points", required=True, help="CSV source X,Y,Z ou GeoTIFF .tif")
    parser.add_argument("-m", "--mesh", required=True, help="Maillage cible .grd")
    parser.add_argument("-o", "--output", required=True, help="Maillage .grd interpolé en sortie")
    parser.add_argument("-n", "--neighbours", type=int, default=1, help="Nombre de plus proches voisins (1 à 10)")
    parser.add_argument("--cpu", action="store_true", help="Forcer l'exécution CPU")
    args = parser.parse_args()

    if args.neighbours < 1 or args.neighbours > 10:
        print("Le nombre de voisins doit être compris entre 1 et 10.", file=sys.stderr)
        sys.exit(1)

    _, _, m_x, m_y, _, m_ikle = read_grd(args.mesh)

    ext = os.path.splitext(args.points)[1].lower()
    if ext in (".tif", ".tiff"):
        m_z = _interp_tif(args.points, m_x, m_y, args.neighbours, use_gpu=not args.cpu)
    else:
        # Chargement des points sources CSV (MNT, Strickler ou CN)
        pts_data = np.loadtxt(args.points, delimiter=",", skiprows=0)
        if pts_data.ndim == 1:
            pts_data = pts_data.reshape(1, -1)
        m_z = _interp_points_array(pts_data, m_x, m_y, args.neighbours, use_gpu=not args.cpu)

    write_grd(args.output, m_x, m_y, m_z, m_ikle)


if __name__ == "__main__":
    main()
