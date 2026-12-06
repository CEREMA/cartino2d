#!/usr/bin/env python3
"""Cartino2D : Interpole un nuage de points XYZ (CSV) sur les nœuds d'un maillage .grd par IDW (cKDTree)."""

import argparse
import os
import sys
import numpy as np
from scipy import spatial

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


def main():
    parser = argparse.ArgumentParser(description="Interpole un CSV XYZ sur un maillage ADCIRC .grd")
    parser.add_argument("-p", "--points", required=True, help="CSV source X,Y,Z (sans en-tête)")
    parser.add_argument("-m", "--mesh", required=True, help="Maillage cible .grd")
    parser.add_argument("-o", "--output", required=True, help="Maillage .grd interpolé en sortie")
    parser.add_argument("-n", "--neighbours", type=int, default=1, help="Nombre de plus proches voisins (1 à 10)")
    parser.add_argument("--cpu", action="store_true", help="Forcer l'exécution CPU")
    args = parser.parse_args()

    if args.neighbours < 1 or args.neighbours > 10:
        print("Le nombre de voisins doit être compris entre 1 et 10.", file=sys.stderr)
        sys.exit(1)

    # Chargement des points sources (MNT, Strickler ou CN)
    pts_data = np.loadtxt(args.points, delimiter=",", skiprows=0)
    if pts_data.ndim == 1:
        pts_data = pts_data.reshape(1, -1)

    _, _, m_x, m_y, _, m_ikle = read_grd(args.mesh)

    # Interpolation GPU CuPy si disponible, sinon repli CPU cKDTree
    m_z = None
    if not args.cpu:
        try:
            m_z = _interp_gpu(pts_data, m_x, m_y, args.neighbours)
        except Exception:
            m_z = None

    if m_z is None:
        tree = spatial.cKDTree(pts_data[:, :2])
        src_z = pts_data[:, 2]

        if args.neighbours == 1:
            # Cas NINTERPMNT = 1 : micro-décalage asymétrique (0,1 mm X, 0,2 mm Y) pour casser
            # toute équidistance sur la grille tout en conservant les vraies coordonnées à l'écriture
            _, idx = tree.query(np.column_stack((m_x + 1.0e-4, m_y + 2.0e-4)), k=1)
            m_z = src_z[idx]
        else:
            # Pondération par l'inverse du carré de la distance (plancher 1e-6 m pour éviter / 0)
            d, idx = tree.query(np.column_stack((m_x, m_y)), k=args.neighbours)
            d = np.maximum(d, 1.0e-6)
            inv_d2 = 1.0 / (d ** 2)
            weights = inv_d2 / np.sum(inv_d2, axis=1, keepdims=True)
            m_z = np.sum(weights * src_z[idx], axis=1)

    write_grd(args.output, m_x, m_y, m_z, m_ikle)


if __name__ == "__main__":
    main()
