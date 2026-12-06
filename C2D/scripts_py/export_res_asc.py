#!/usr/bin/env python3
"""Cartino2D : Exporte une variable et un pas de temps d'un fichier Serafin TELEMAC vers une grille ESRI .asc."""

import argparse
import numpy as np
import matplotlib.tri as mtri
from data_manip.extraction.telemac_file import TelemacFile


_CUDA_RASTER_KERNEL = r'''
extern "C" __global__
void rasterize_triangles_f64(
    const int nelem,
    const int* __restrict__ ikle,
    const double* __restrict__ x,
    const double* __restrict__ y,
    const double* __restrict__ val,
    const int nx,
    const int ny,
    const double x0,
    const double y0,
    const double dx,
    const double dy,
    double* __restrict__ out
) {
    int e = blockDim.x * blockIdx.x + threadIdx.x;
    if (e >= nelem) return;

    int i0 = ikle[e * 3 + 0];
    int i1 = ikle[e * 3 + 1];
    int i2 = ikle[e * 3 + 2];

    double x_0 = x[i0], y_0 = y[i0], v_0 = val[i0];
    double x_1 = x[i1], y_1 = y[i1], v_1 = val[i1];
    double x_2 = x[i2], y_2 = y[i2], v_2 = val[i2];

    double denom = (y_1 - y_2) * (x_0 - x_2) + (x_2 - x_1) * (y_0 - y_2);
    if (fabs(denom) < 1e-20) return;
    double inv_denom = 1.0 / denom;

    double xmin = fmin(x_0, fmin(x_1, x_2));
    double xmax = fmax(x_0, fmax(x_1, x_2));
    double ymin = fmin(y_0, fmin(y_1, y_2));
    double ymax = fmax(y_0, fmax(y_1, y_2));

    int ix_min = (int)floor((xmin - x0) / dx);
    int ix_max = (int)ceil((xmax - x0) / dx);
    int iy_min = (int)floor((ymin - y0) / dy);
    int iy_max = (int)ceil((ymax - y0) / dy);

    if (ix_min < 0) ix_min = 0;
    if (iy_min < 0) iy_min = 0;
    if (ix_max >= nx) ix_max = nx - 1;
    if (iy_max >= ny) iy_max = ny - 1;

    const double eps = -1e-11;
    for (int iy = iy_min; iy <= iy_max; ++iy) {
        double py = y0 + iy * dy;
        for (int ix = ix_min; ix <= ix_max; ++ix) {
            double px = x0 + ix * dx;
            double w0 = ((y_1 - y_2) * (px - x_2) + (x_2 - x_1) * (py - y_2)) * inv_denom;
            if (w0 < eps) continue;
            double w1 = ((y_2 - y_0) * (px - x_2) + (x_0 - x_2) * (py - y_2)) * inv_denom;
            if (w1 < eps) continue;
            double w2 = 1.0 - w0 - w1;
            if (w2 < eps) continue;
            out[iy * nx + ix] = w0 * v_0 + w1 * v_1 + w2 * v_2;
        }
    }
}
'''


def _interpolate_gpu(x, y, ikle, values, x_regs, y_regs):
    import glob, os, sys
    for d in glob.glob(os.path.join(sys.prefix, "Lib", "site-packages", "nvidia", "*", "bin")):
        if os.path.isdir(d):
            os.environ["PATH"] = d + os.pathsep + os.environ.get("PATH", "")
            if hasattr(os, "add_dll_directory"):
                os.add_dll_directory(d)
    import cupy as cp
    if cp.cuda.runtime.getDeviceCount() < 1:
        raise RuntimeError("No CUDA device")
    nx = len(x_regs)
    ny = len(y_regs)
    dx = float(x_regs[1] - x_regs[0]) if nx > 1 else 1.0
    dy = float(y_regs[1] - y_regs[0]) if ny > 1 else 1.0

    d_ikle = cp.asarray(np.ascontiguousarray(ikle, dtype=np.int32))
    d_x = cp.asarray(np.ascontiguousarray(x, dtype=np.float64))
    d_y = cp.asarray(np.ascontiguousarray(y, dtype=np.float64))
    d_val = cp.asarray(np.ascontiguousarray(values, dtype=np.float64))
    d_out = cp.full((ny, nx), -9999.0, dtype=cp.float64)

    kernel = cp.RawKernel(_CUDA_RASTER_KERNEL, "rasterize_triangles_f64")
    nelem = int(ikle.shape[0])
    threads = 256
    blocks = (nelem + threads - 1) // threads
    kernel(
        (blocks,), (threads,),
        (nelem, d_ikle, d_x, d_y, d_val, nx, ny, float(x_regs[0]), float(y_regs[0]), dx, dy, d_out)
    )
    cp.cuda.Stream.null.synchronize()
    return cp.asnumpy(d_out)


def main():
    parser = argparse.ArgumentParser(description="Exporte une variable TELEMAC (.res/.slf) vers un raster .asc")
    parser.add_argument("-i", "--input", required=True, help="Fichier Serafin .res/.slf en entrée")
    parser.add_argument("-v", "--var-index", type=int, required=True, help="Indice de la variable (base 0)")
    parser.add_argument("-t", "--time-index", type=int, required=True, help="Indice du pas de temps (base 0)")
    parser.add_argument("-s", "--spacing", type=float, required=True, help="Résolution de la grille (m)")
    parser.add_argument("-o", "--output", required=True, help="Fichier raster ESRI .asc en sortie")
    parser.add_argument("--cpu", action="store_true", help="Forcer l'exécution CPU")
    args = parser.parse_args()

    # Lecture du maillage et des valeurs via TelemacFile d'openTELEMAC
    tf = TelemacFile(args.input)
    try:
        x = tf.meshx
        y = tf.meshy
        ikle = tf.ikle2
        var_name = tf.varnames[args.var_index]
        values = tf.get_data_value(var_name, args.time_index)
    finally:
        tf.close()

    # Construction de la grille régulière centrée aux pixels sur l'emprise du maillage
    triang = mtri.Triangulation(x, y, ikle)
    range_x = x.max() - x.min() + args.spacing
    range_y = y.max() - y.min() + args.spacing
    num_x = int(divmod(range_x, args.spacing)[0])
    num_y = int(divmod(range_y, args.spacing)[0])

    xreg, yreg = np.meshgrid(
        np.linspace(x.min(), x.max(), num_x),
        np.linspace(y.min(), y.max(), num_y),
    )
    x_regs = xreg[1, :]
    y_regs = yreg[:, 1]

    # Interpolation linéaire sur les triangles (GPU CuPy si disponible, sinon CPU matplotlib)
    z = None
    if not args.cpu:
        try:
            z = _interpolate_gpu(x, y, ikle, values, x_regs, y_regs)
        except Exception:
            z = None
    if z is None:
        triang = mtri.Triangulation(x, y, ikle)
        interpolator = mtri.LinearTriInterpolator(triang, values)
        z = np.array(interpolator(xreg, yreg), dtype=np.float64)
        z[np.isnan(z)] = -9999.0

    # Décalage d'un demi-pixel car l'interpolation est évaluée au centre des cellules
    header_str = (
        f"ncols        {z.shape[1]}\n"
        f"nrows        {z.shape[0]}\n"
        f"xllcorner    {x_regs[0] - args.spacing / 2}\n"
        f"yllcorner    {y_regs[0] - args.spacing / 2}\n"
        f"cellsize     {args.spacing}\n"
        f"NODATA_value -9999.0"
    )
    # Inversion verticale (flipud) car le format ESRI ASCII démarre en haut à gauche
    np.savetxt(args.output, np.flipud(z), fmt="%.3f", header=header_str, comments="", delimiter=" ")


if __name__ == "__main__":
    main()
