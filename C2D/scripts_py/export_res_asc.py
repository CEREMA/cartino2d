#!/usr/bin/env python3
"""Cartino2D : Exporte une variable et un pas de temps d'un fichier Serafin TELEMAC vers une grille ESRI .asc."""

import argparse
import numpy as np
import matplotlib.tri as mtri
from data_manip.extraction.telemac_file import TelemacFile


def main():
    parser = argparse.ArgumentParser(description="Exporte une variable TELEMAC (.res/.slf) vers un raster .asc")
    parser.add_argument("-i", "--input", required=True, help="Fichier Serafin .res/.slf en entrée")
    parser.add_argument("-v", "--var-index", type=int, required=True, help="Indice de la variable (base 0)")
    parser.add_argument("-t", "--time-index", type=int, required=True, help="Indice du pas de temps (base 0)")
    parser.add_argument("-s", "--spacing", type=float, required=True, help="Résolution de la grille (m)")
    parser.add_argument("-o", "--output", required=True, help="Fichier raster ESRI .asc en sortie")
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

    # Interpolation linéaire sur les triangles ; les points hors maillage (NaN) passent à -9999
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
    np.savetxt(args.output, np.flipud(z), fmt="%10.3f", header=header_str, comments="", delimiter="")


if __name__ == "__main__":
    main()
