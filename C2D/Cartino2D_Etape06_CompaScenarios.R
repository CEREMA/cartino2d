# ==============================================================================
# CARTINO2D - COMPARAISON INTERACTIVE DES SCENARIOS / FONCTIONS DE PRODUCTION
# ==============================================================================
# Fonction independante, relancable a tout moment (meme avant la fin de tous
# les calculs) :
#   1) Lit tous les fichiers *SC.txt disponibles dans dsnlayerC
#   2) Regroupe les variantes (FPROD + AMC) par evenement de pluie
#   3) Genere 1 graphique PNG (ggplot2) par couple (Evenement x Section)
#   4) Genere un CSV de synthese (Qmax, Tpic)
#   5) Genere une carte HTML legere (Leaflet) avec contour, fond relief/OSM/IGN,
#      sections de controle : apercu du graphique au survol, ouverture en grand
#      au double-clic.
# ==============================================================================

#' Parse un fichier *SC.txt TELEMAC en data.frame (TIME_H + colonnes par section)
c2d_read_sc_txt <- function(filepath) {
  lns <- tryCatch(readLines(filepath, warn = FALSE), error = function(e) character(0))
  if (length(lns) < 3) return(NULL)

  # Trouver la ligne d'en-tete (premiere ligne non-commentaire contenant TIME ou des noms)
  idx_data <- which(!grepl("^\\s*#", lns) & nzchar(trimws(lns)))
  if (length(idx_data) < 2) return(NULL)

  # Verifier si la premiere ligne non-# est numerique ou un header
  first_toks <- strsplit(trimws(lns[idx_data[1]]), "\\s+")[[1]]
  is_hdr <- any(is.na(suppressWarnings(as.numeric(first_toks))))

  if (is_hdr) {
    col_names <- first_toks
    data_lns <- lns[idx_data[-1]]
  } else {
    # Chercher les noms dans les lignes de commentaires precedentes
    hdr_lns <- lns[seq_len(idx_data[1] - 1L)]
    hdr_lns <- hdr_lns[grepl("TIME|SECTION|SC", hdr_lns, ignore.case = TRUE)]
    if (length(hdr_lns) > 0) {
      col_names <- strsplit(trimws(gsub("^#+", "", tail(hdr_lns, 1))), "\\s+")[[1]]
    } else {
      col_names <- c("TIME", paste0("SC", seq_len(length(first_toks) - 1L)))
    }
    data_lns <- lns[idx_data]
  }

  tab <- tryCatch(
    utils::read.table(text = paste(data_lns, collapse = "\n"), header = FALSE, fill = TRUE),
    error = function(e) NULL
  )
  if (is.null(tab) || nrow(tab) == 0 || ncol(tab) < 2) return(NULL)

  if (length(col_names) >= ncol(tab)) {
    names(tab) <- col_names[seq_len(ncol(tab))]
  } else {
    names(tab) <- c("TIME", paste0("SC", seq_len(ncol(tab) - 1L)))
  }
  names(tab)[1] <- "TIME"
  tab$TIME_H <- suppressWarnings(as.numeric(tab$TIME)) / 3600
  tab <- tab[is.finite(tab$TIME_H), , drop = FALSE]
  tab
}

#' Extrait (evenement, variante) depuis le nom d'un fichier *SC.txt
c2d_parse_sc_name <- function(fname) {
  base <- sub("SC\\.txt$", "", basename(fname))
  tag_pat <- "_(SCSCSWI[0-9]*|SCSSWI[0-9]*|SCSC|SCS|GAPONDSWI[0-9]*|GAPOND|GASWI[0-9]*|GA)$"
  m_tag <- regmatches(base, regexpr(tag_pat, base, perl = TRUE))
  tag <- if (length(m_tag) == 1 && nzchar(m_tag)) sub("^_", "", m_tag) else "STANDARD"

  if (tag %in% c("SCS", "SCSC", "STANDARD")) {
    m_amc <- regmatches(base, regexpr("_AMC[1-3]", base, ignore.case = TRUE))
    if (length(m_amc) == 1 && nzchar(m_amc)) {
      tag <- paste0(tag, " (", toupper(sub("^_", "", m_amc)), ")")
    }
  }

  evt <- sub("_AMC[1-3].*$", "", base, ignore.case = TRUE)
  evt <- sub(tag_pat, "", evt, perl = TRUE)
  list(evenement = evt, variante = tag)
}

#' Fonction principale independante de comparaison des scenarios (PNG + HTML)
#'
#' @param dsnlayer Repertoire racine du projet
#' @param dsnlayerC Repertoire du secteur (contenant *SC.txt, SectControl_Select, etc.)
#' @param contour Optionnel : ligne sf du secteur
c2d_comparaison_scenarios <- function(dsnlayer, dsnlayerC, contour = NULL) {
  message("[COMPA] Demarrage comparaison des scenarios dans : ", dsnlayerC)

  sc_files <- list.files(dsnlayerC, pattern = "SC\\.txt$", full.names = TRUE)
  if (length(sc_files) == 0) {
    message("[COMPA] Aucun fichier *SC.txt trouve dans ", dsnlayerC)
    return(invisible(NULL))
  }

  dir_compa <- file.path(dsnlayerC, "Comparaison_Scenarios")
  dir_png   <- file.path(dir_compa, "png")
  dir.create(dir_png, recursive = TRUE, showWarnings = FALSE)

  # 1. Lecture de tous les *SC.txt disponibles
  records <- list()
  for (f in sc_files) {
    df <- c2d_read_sc_txt(f)
    if (is.null(df) || nrow(df) == 0) next
    info <- c2d_parse_sc_name(f)
    sc_cols <- setdiff(names(df), c("TIME", "TIME_H"))
    for (sc_col in sc_cols) {
      q_vals <- suppressWarnings(as.numeric(df[[sc_col]]))
      if (all(!is.finite(q_vals))) next
      records[[length(records) + 1L]] <- data.frame(
        EVENEMENT = info$evenement,
        VARIANTE  = info$variante,
        SECTION   = sc_col,
        TIME_H    = df$TIME_H,
        DEBIT     = q_vals,
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(records) == 0) {
    message("[COMPA] Aucune serie exploitable dans les *SC.txt.")
    return(invisible(NULL))
  }

  all_df <- do.call(rbind, records)
  evts_u <- sort(unique(all_df$EVENEMENT))
  secs_u <- sort(unique(all_df$SECTION))

  # 2. Generation des PNG ggplot2 + tableau synthese Qmax / Tpic
  synthese_list <- list()
  png_map <- list() # png_map[[evt]][[sec]] = chemin relatif "png/..."

  for (ev in evts_u) {
    png_map[[ev]] <- list()
    df_ev <- all_df[all_df$EVENEMENT == ev, , drop = FALSE]
    ev_clean <- gsub("[^A-Za-z0-9_-]", "_", ev)

    for (sc in unique(df_ev$SECTION)) {
      df_sub <- df_ev[df_ev$SECTION == sc, , drop = FALSE]
      df_sub <- df_sub[is.finite(df_sub$DEBIT), , drop = FALSE]
      if (nrow(df_sub) == 0) next

      # Synthese Qmax / Tpic par variante
      vars_u <- sort(unique(df_sub$VARIANTE))
      sub_txt <- character(0)
      for (v in vars_u) {
        dv <- df_sub[df_sub$VARIANTE == v, , drop = FALSE]
        idx_max <- which.max(abs(dv$DEBIT))
        qmax <- dv$DEBIT[idx_max]
        tpic <- dv$TIME_H[idx_max]
        synthese_list[[length(synthese_list) + 1L]] <- data.frame(
          EVENEMENT = ev, SECTION = sc, VARIANTE = v,
          QMAX_M3S = round(qmax, 3), TPIC_H = round(tpic, 2),
          stringsAsFactors = FALSE
        )
        sub_txt <- c(sub_txt, sprintf("%s: %.1f m3/s", v, qmax))
      }

      sc_clean <- gsub("[^A-Za-z0-9_-]", "_", sc)
      png_rel <- file.path("png", paste0("Compa_", ev_clean, "_", sc_clean, ".png"))
      png_abs <- file.path(dir_compa, png_rel)

      p <- ggplot2::ggplot(df_sub, ggplot2::aes(x = TIME_H, y = DEBIT, color = VARIANTE)) +
        ggplot2::geom_line(linewidth = 0.9, alpha = 0.9) +
        ggplot2::labs(
          title    = paste0("Section ", sc, " — ", ev),
          subtitle = paste(sub_txt, collapse = " | "),
          x        = "Temps (heures)",
          y        = "Débit (m³/s)",
          color    = "Variante"
        ) +
        ggplot2::theme_minimal(base_size = 11) +
        ggplot2::theme(
          legend.position = "bottom",
          plot.subtitle   = ggplot2::element_text(size = 8.5, color = "#444444")
        )

      ggplot2::ggsave(filename = png_abs, plot = p, width = 9.5, height = 5.2, dpi = 120, bg = "white")
      png_map[[ev]][[sc]] <- gsub("\\\\", "/", png_rel)
    }
  }

  if (length(synthese_list) > 0) {
    syn_df <- do.call(rbind, synthese_list)
    utils::write.csv2(syn_df, file.path(dir_compa, "Synthese_Qmax_Scenarios.csv"), row.names = FALSE)
  }

  # 3. Carte HTML interactive legere (Leaflet) : contour + sections de controle
  #    Survol = apercu du PNG comparatif ; Double-clic = ouverture en grand
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    message("[COMPA] PNG generes (", length(evts_u), " evenement(s)), jsonlite requis pour la carte HTML.")
    return(invisible(dir_compa))
  }

  # Charger contour secteur en WGS84
  contour_geojson <- "null"
  center_lat <- 46.5
  center_lon <- 2.5
  path_cont <- if (exists("c2d_find_vec", mode = "function")) {
    c2d_find_vec(dsnlayerC, "Step_Cartino2d_1_Contour")
  } else {
    file.path(dsnlayerC, "Step_Cartino2d_1_Contour.gpkg")
  }
  if (!is.null(path_cont) && file.exists(path_cont)) {
    cont_sf <- tryCatch(sf::st_transform(sf::st_read(path_cont, quiet = TRUE), 4326), error = function(e) NULL)
    if (!is.null(cont_sf)) {
      bb <- sf::st_bbox(cont_sf)
      center_lon <- mean(c(bb["xmin"], bb["xmax"]))
      center_lat <- mean(c(bb["ymin"], bb["ymax"]))
      tmp_gj <- tempfile(fileext = ".geojson")
      sf::st_write(cont_sf, tmp_gj, driver = "GeoJSON", delete_dsn = TRUE, quiet = TRUE)
      contour_geojson <- paste(readLines(tmp_gj, warn = FALSE), collapse = "\n")
      unlink(tmp_gj)
    }
  }

  # Charger sections de controle en WGS84
  sc_features <- list()
  path_sc <- if (exists("c2d_find_vec", mode = "function")) {
    c2d_find_vec(dsnlayerC, "SectControl_Select")
  } else {
    file.path(dsnlayerC, "SectControl_Select.gpkg")
  }
  if (!is.null(path_sc) && file.exists(path_sc)) {
    sc_sf <- tryCatch(sf::st_transform(sf::st_read(path_sc, quiet = TRUE), 4326), error = function(e) NULL)
    if (!is.null(sc_sf) && nrow(sc_sf) > 0) {
      id_col <- if ("ID" %in% names(sc_sf)) as.character(sc_sf$ID) else paste0("SC", seq_len(nrow(sc_sf)))
      for (k in seq_len(nrow(sc_sf))) {
        pts <- sf::st_coordinates(sc_sf[k, ])
        coords_ll <- lapply(seq_len(nrow(pts)), function(r) c(pts[r, "Y"], pts[r, "X"]))
        sc_features[[length(sc_features) + 1L]] <- list(
          id     = id_col[k],
          coords = coords_ll
        )
      }
    }
  }

  html_path <- file.path(dir_compa, "Comparaison_Scenarios.html")
  html_lines <- c(
    '<!DOCTYPE html>',
    '<html lang="fr"><head><meta charset="utf-8"/>',
    paste0('<title>Comparaison Scénarios — ', basename(dsnlayerC), '</title>'),
    '<link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css"/>',
    '<script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>',
    '<style>',
    '  html, body, #map { height: 100%; margin: 0; font-family: Arial, sans-serif; }',
    '  .ctrl-box { position: absolute; top: 10px; right: 10px; z-index: 1000; background: #fff; padding: 10px 12px; border-radius: 6px; box-shadow: 0 2px 8px rgba(0,0,0,0.25); max-width: 360px; }',
    '  .ctrl-box select { width: 100%; margin-top: 6px; padding: 4px; }',
    '  .sc-tooltip { max-width: 480px; }',
    '  .sc-tooltip img { width: 440px; height: auto; display: block; margin-top: 4px; border: 1px solid #ddd; }',
    '</style></head><body>',
    '<div id="map"></div>',
    '<div class="ctrl-box">',
    paste0('  <strong>', basename(dsnlayerC), '</strong><br/>'),
    '  <small>Survoler une section = aperçu | Double-clic = ouvrir en grand</small>',
    '  <select id="evtSelect"></select>',
    '</div>',
    '<script>',
    paste0('const CENTER = [', center_lat, ', ', center_lon, '];'),
    paste0('const CONTOUR_GJ = ', contour_geojson, ';'),
    paste0('const SC_LIST = ', jsonlite::toJSON(sc_features, auto_unbox = TRUE), ';'),
    paste0('const PNG_MAP = ', jsonlite::toJSON(png_map, auto_unbox = TRUE), ';'),
    paste0('const EVTS = ', jsonlite::toJSON(evts_u, auto_unbox = FALSE), ';'),
    'const map = L.map("map", { doubleClickZoom: false }).setView(CENTER, 12);',
    'const osm = L.tileLayer("https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png", { attribution: "OSM" }).addTo(map);',
    'const topo = L.tileLayer("https://{s}.tile.opentopomap.org/{z}/{x}/{y}.png", { attribution: "OpenTopoMap (Relief)" });',
    'const ignOrtho = L.tileLayer("https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=ORTHOIMAGERY.ORTHOPHOTOS&STYLE=normal&FORMAT=image/jpeg&TILEMATRIXSET=PM&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}", { attribution: "IGN Ortho" });',
    'L.control.layers({ "OpenStreetMap": osm, "Relief (OpenTopoMap)": topo, "Ortho IGN": ignOrtho }, null, { position: "topleft" }).addTo(map);',
    'if (CONTOUR_GJ) {',
    '  const cl = L.geoJSON(CONTOUR_GJ, { style: { color: "#1d4ed8", weight: 2, fillOpacity: 0.06 } }).addTo(map);',
    '  map.fitBounds(cl.getBounds());',
    '}',
    'const sel = document.getElementById("evtSelect");',
    'EVTS.forEach(e => { const o = document.createElement("option"); o.value = e; o.textContent = e; sel.appendChild(o); });',
    'let scLayer = L.layerGroup().addTo(map);',
    'function findPng(evt, scId) {',
    '  const m = PNG_MAP[evt] || {};',
    '  if (m[scId]) return m[scId];',
    '  const k = Object.keys(m).find(x => x.includes(scId) || scId.includes(x));',
    '  return k ? m[k] : null;',
    '}',
    'function renderSC() {',
    '  scLayer.clearLayers();',
    '  const evt = sel.value;',
    '  SC_LIST.forEach(sc => {',
    '    const png = findPng(evt, sc.id);',
    '    const line = L.polyline(sc.coords, { color: png ? "#dc2626" : "#6b7280", weight: 5 }).addTo(scLayer);',
    '    const html = png',
    '      ? `<div class="sc-tooltip"><b>Section ${sc.id}</b><br/><small>Double-clic pour ouvrir en grand</small><img src="${png}"/></div>`',
    '      : `<div><b>Section ${sc.id}</b><br/>Aucun graphique pour cet événement</div>`;',
    '    line.bindTooltip(html, { sticky: true, direction: "auto", opacity: 0.97 });',
    '    if (png) line.on("dblclick", () => window.open(png, "_blank"));',
    '  });',
    '}',
    'sel.addEventListener("change", renderSC);',
    'renderSC();',
    '</script></body></html>'
  )
  writeLines(html_lines, html_path, useBytes = TRUE)

  message("[COMPA] Terminé : ", length(evts_u), " événement(s), ", length(secs_u),
          " section(s) -> ", html_path)
  invisible(list(dir = dir_compa, html = html_path, png_map = png_map))
}
