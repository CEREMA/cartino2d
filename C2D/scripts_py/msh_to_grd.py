#!/usr/bin/env python3
"""Cartino2D : Convertit un maillage Gmsh v2 (.msh2) en fichier ADCIRC (.grd) orienté CCW."""

import argparse
import numpy as np
from mesh_utils import ensure_ccw, write_grd


def main():
    parser = argparse.ArgumentParser(description="Convertit un fichier Gmsh v2 .msh2 en .grd ADCIRC")
    parser.add_argument("-i", "--input", required=True, help="Fichier .msh2 en entrée")
    parser.add_argument("-o", "--output", required=True, help="Fichier .grd en sortie")
    args = parser.parse_args()

    with open(args.input, "r", encoding="utf-8", errors="replace") as f:
        lines = f.readlines()

    # Dans le format Gmsh v2 ASCII : ligne 5 (index 4) = nombre de nœuds
    n_nodes = int(lines[4].strip())
    nodes_data = np.loadtxt(lines[5 : 5 + n_nodes], dtype=np.float64)
    x = nodes_data[:, 1]
    y = nodes_data[:, 2]
    z = nodes_data[:, 3]

    # Après $EndNodes et $Elements, lecture du nombre total d'éléments (1D + 2D)
    n_elems_total = int(lines[5 + n_nodes + 2].strip())
    # Ne conserver que les triangles 2D (lignes Gmsh à 8 colonnes = 7 espaces)
    elem_lines = [
        ln for ln in lines[5 + n_nodes + 3 : 5 + n_nodes + 3 + n_elems_total]
        if ln.count(" ") == 7
    ]
    elem_data = np.loadtxt(elem_lines, dtype=np.int32)
    if elem_data.ndim == 1:
        elem_data = elem_data.reshape(1, -1)

    # Colonnes 5..7 = sommets du triangle (passage base 1 -> base 0) puis orientation CCW
    ikle_0based = ensure_ccw(x, y, elem_data[:, 5:8] - 1)
    write_grd(args.output, x, y, z, ikle_0based)


if __name__ == "__main__":
    main()
