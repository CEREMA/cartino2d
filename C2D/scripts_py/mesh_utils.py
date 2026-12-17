"""Utilitaires de maillage Cartino2D : lecture/écriture ADCIRC (.grd), orientation CCW et extraction de frontières."""

import numpy as np


def read_grd(filepath):
    """Lit un maillage au format ADCIRC (.grd).

    Retourne (n_nodes, n_elems, x, y, z, ikle_0based) avec indices de nœuds en base 0.
    """
    with open(filepath, "r", encoding="utf-8", errors="replace") as f:
        f.readline()  # Ligne d'en-tête ("ADCIRC")
        counts = f.readline().split()
        n_elems = int(counts[0])
        n_nodes = int(counts[1])

        # Lecture des coordonnées (x, y, z) de chaque nœud
        x = np.empty(n_nodes, dtype=np.float64)
        y = np.empty(n_nodes, dtype=np.float64)
        z = np.empty(n_nodes, dtype=np.float64)
        for i in range(n_nodes):
            parts = f.readline().split()
            x[i] = float(parts[1])
            y[i] = float(parts[2])
            z[i] = float(parts[3])

        # Lecture de la connectivité des triangles (convertie de base 1 vers base 0)
        ikle = np.empty((n_elems, 3), dtype=np.int32)
        for i in range(n_elems):
            parts = f.readline().split()
            ikle[i, 0] = int(parts[2]) - 1
            ikle[i, 1] = int(parts[3]) - 1
            ikle[i, 2] = int(parts[4]) - 1

    return n_nodes, n_elems, x, y, z, ikle


def write_grd(filepath, x, y, z, ikle_0based):
    """Écrit un maillage triangulaire au format ADCIRC (.grd)."""
    n_nodes = len(x)
    n_elems = len(ikle_0based)
    with open(filepath, "w", encoding="utf-8") as fout:
        fout.write("ADCIRC\n")
        fout.write(f"{n_elems} {n_nodes}\n")
        for i in range(n_nodes):
            fout.write(f"{i + 1} {x[i]:.3f} {y[i]:.3f} {z[i]:.3f}\n")
        for i in range(n_elems):
            # Ré-indexation en base 1 pour le format ADCIRC ("3" = triangle à 3 sommets)
            fout.write(
                f"{i + 1} 3 {ikle_0based[i, 0] + 1} {ikle_0based[i, 1] + 1} {ikle_0based[i, 2] + 1}\n"
            )


def ensure_ccw(x, y, ikle_0based):
    """Force l'orientation trigonométrique (CCW) de tous les triangles (exigée par TELEMAC)."""
    n1 = ikle_0based[:, 0]
    n2 = ikle_0based[:, 1]
    n3 = ikle_0based[:, 2]
    # Produit vectoriel 2D : négatif ou nul => triangle orienté en sens horaire (CW)
    cross = (y[n3] - y[n1]) * (x[n2] - x[n1]) - (y[n2] - y[n1]) * (x[n3] - x[n1])
    cw_mask = cross <= 0.0
    if np.any(cw_mask):
        # Inversion des sommets 1 et 3 pour repasser en sens anti-horaire
        tmp = ikle_0based[cw_mask, 0].copy()
        ikle_0based[cw_mask, 0] = ikle_0based[cw_mask, 2]
        ikle_0based[cw_mask, 2] = tmp
    return ikle_0based


def extract_boundary_and_ipobo(n_nodes, ikle_0based):
    """Extrait les boucles de frontière ordonnées (base 1) et le tableau IPOBO pour TELEMAC."""
    # Toutes les arêtes orientées des triangles (u -> v)
    edges = np.vstack([
        ikle_0based[:, [0, 1]],
        ikle_0based[:, [1, 2]],
        ikle_0based[:, [2, 0]],
    ])
    u = edges[:, 0].astype(np.int64)
    v = edges[:, 1].astype(np.int64)
    fwd_keys = u * n_nodes + v
    rev_keys = v * n_nodes + u

    # Une arête est sur la frontière si l'arête opposée (v -> u) n'appartient à aucun autre triangle
    bnd_edges = edges[~np.isin(fwd_keys, rev_keys)]
    next_node = {int(eu): int(ev) for eu, ev in bnd_edges}

    # Parcours chaîné de chaque boucle fermée (contour extérieur + îlots éventuels)
    unvisited = set(next_node.keys())
    bnd_nodes_1based = []
    while unvisited:
        start = min(unvisited)
        curr = start
        while curr in unvisited:
            unvisited.remove(curr)
            bnd_nodes_1based.append(curr + 1)
            nxt = next_node.get(curr)
            if nxt is None or nxt == start:
                break
            curr = nxt

    # IPOBO vaut 0 à l'intérieur du domaine et le rang frontière (1..N_bord) sur les nœuds de bord
    ipobo = np.zeros(n_nodes, dtype=np.int32)
    for bnd_idx, node_1based in enumerate(bnd_nodes_1based, start=1):
        ipobo[node_1based - 1] = bnd_idx

    return bnd_nodes_1based, ipobo
