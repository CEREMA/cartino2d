#!/usr/bin/env python3
"""Cartino2D : Assemble bathy, frottement et CN (.grd) en un fichier Serafin (.slf) et un fichier (.cli) TELEMAC."""

import argparse
import sys
import numpy as np
from data_manip.formats.selafin import Selafin
from mesh_utils import read_grd, ensure_ccw, extract_boundary_and_ipobo


def main():
    parser = argparse.ArgumentParser(description="Construit le .slf et le .cli TELEMAC depuis les .grd")
    parser.add_argument("-b", "--bathy", required=True, help="Fichier .grd bathymétrie (BOTTOM)")
    parser.add_argument("-f", "--friction", required=True, help="Fichier .grd frottement (BOTTOM FRICTION)")
    parser.add_argument("-c", "--cn", required=True, help="Fichier .grd Curve Number (CN)")
    parser.add_argument("-p", "--precision", choices=("single", "double"), default="single")
    parser.add_argument("-o", "--output", required=True, help="Fichier .slf en sortie")
    args = parser.parse_args()

    n1, e1, x, y, z1, ikle = read_grd(args.bathy)
    n2, e2, _, _, z2, _ = read_grd(args.friction)
    n3, e3, _, _, z3, _ = read_grd(args.cn)

    if (n1 != n2) or (e1 != e2) or (n1 != n3) or (e1 != e3):
        print("Les maillages d'entrée n'ont pas le même nombre de nœuds ou d'éléments.", file=sys.stderr)
        sys.exit(1)

    # Vérification de l'orientation CCW et extraction de la frontière pour IPOBO et .cli
    ikle = ensure_ccw(x, y, ikle)
    bnd_nodes, ipobo = extract_boundary_and_ipobo(n1, ikle)

    # Génération du fichier de conditions aux limites par défaut (bords solides 2 2 2)
    cli_file = args.output.rsplit(".", 1)[0] + ".cli"
    cli_base = "2 2 2 0.000 0.000 0.000 0.000 2 0.000 0.000 0.000 "
    with open(cli_file, "w", encoding="utf-8") as fcli:
        for idx, node_1based in enumerate(bnd_nodes, start=1):
            fcli.write(f"{cli_base}{node_1based} {idx}\n")

    # Écriture du fichier Serafin via la classe officielle Selafin d'openTELEMAC
    ftype, fsize = ("f", 4) if args.precision == "single" else ("d", 8)

    slf = Selafin("")
    slf.title = "created with Cartino2D".ljust(80)
    slf.nbv1 = 3
    slf.nbv2 = 0
    slf.varnames = ["BOTTOM          ", "BOTTOM FRICTION ", "CN              "]
    slf.varunits = ["M               ", "                ", "                "]
    slf.npoin2 = n1
    slf.npoin3 = n1
    slf.nelem2 = e1
    slf.nelem3 = e1
    slf.ndp2 = 3
    slf.ndp3 = 3
    slf.nplan = 1
    slf.iparam = [1, 0, 0, 0, 0, 0, 0, 0, 0, 1]
    slf.datetime = [1900, 1, 1, 0, 0, 0]
    slf.ikle2 = ikle
    slf.ikle3 = ikle
    slf.ipob2 = ipobo
    slf.ipob3 = ipobo
    slf.meshx = x
    slf.meshy = y
    slf.fole.update({
        "name": args.output,
        "endian": ">",
        "float": (ftype, fsize),
        "hook": open(args.output, "wb"),
    })
    slf.append_header_slf()
    slf.append_core_time_slf(0.0)
    slf.append_core_vars_slf(np.vstack([z1, z2, z3]))
    slf.fole["hook"].close()


if __name__ == "__main__":
    main()
