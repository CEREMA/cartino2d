#!/usr/bin/env python3
"""Cartino2D : Interpole un nuage de points XYZ (CSV) sur les nœuds d'un maillage .grd par IDW (cKDTree)."""

import argparse
import sys
import numpy as np
from scipy import spatial
from mesh_utils import read_grd, write_grd


def main():
    parser = argparse.ArgumentParser(description="Interpole un CSV XYZ sur un maillage ADCIRC .grd")
    parser.add_argument("-p", "--points", required=True, help="CSV source X,Y,Z (sans en-tête)")
    parser.add_argument("-m", "--mesh", required=True, help="Maillage cible .grd")
    parser.add_argument("-o", "--output", required=True, help="Maillage .grd interpolé en sortie")
    parser.add_argument("-n", "--neighbours", type=int, default=1, help="Nombre de plus proches voisins (1 à 10)")
    args = parser.parse_args()

    if args.neighbours < 1 or args.neighbours > 10:
        print("Le nombre de voisins doit être compris entre 1 et 10.", file=sys.stderr)
        sys.exit(1)

    # Chargement des points sources (MNT, Strickler ou CN)
    pts_data = np.loadtxt(args.points, delimiter=",", skiprows=0)
    if pts_data.ndim == 1:
        pts_data = pts_data.reshape(1, -1)

    _, _, m_x, m_y, _, m_ikle = read_grd(args.mesh)

    # Construction de l'arbre spatial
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
