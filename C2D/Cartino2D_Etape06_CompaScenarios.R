# ==============================================================================
# CARTINO2D - ETAPE 17 (MENU 13) : COMPARAISON DES SCENARIOS / FPROD
# ==============================================================================
# Module independant, relancable a tout moment (meme avant la fin de tous
# les calculs) :
#   1) Lit tous les fichiers *SC.txt disponibles (format 9 colonnes Cartino2D :
#      nom, numsec, Time, Q, Zmoy, Zmax, Zmin, Hmax, Htot)
#   2) Joint avec SectControl_Select (ID -> NOM) et charge l'Observation si
#      presente dans _SectionsControles/<NOMPOST>
#   3) Regroupe les variantes par evenement (ex: Evts201808) et par section
#   4) Genere 1 graphique JPG propre (style Obs_sim : Date en X, Q m3/s en Y,
#      titre <NOM_SECTION>_<SECTEUR>_<EvtsYYYYMM>, legende en haut a droite)
#   5) Genere un CSV de synthese (Qmax, Tpic)
#   6) Genere une carte HTML legere (Leaflet) : contour + fond OSM/Relief/IGN
#      + sections de controle (survol = apercu JPG, double-clic = grand format)
# ==============================================================================

#' Extrait la date de debut (POSIXct UTC) et l'etiquette d'evenement (ex: Evts201808)
c2d_parse_sc_meta <- function(fname, nom_secteur) {
  base <- sub("SC\\.txt$", "", basename(fname))

  # 1) Date de debut depuis EvtsYYYYMMDDHHMM ou EvtYYYYMMDDHHMM
  m_dt <- regmatches(base, regexpr("Evts?(\\d{8,12})", base, ignore.case = TRUE))
  date_deb <- as.POSIXct("2000-01-01 00:00:00", tz = "UTC")
  evt_code <- NULL
  if (length(m_dt) == 1 && nzchar(m_dt)) {
    digits <- gsub("[^0-9]", "", m_dt)
    if (nchar(digits) >= 12) {
      date_deb <- as.POSIXct(substr(digits, 1, 12), format = "%Y%m%d%H%M", tz = "UTC")
    } else if (nchar(digits) >= 8) {
      date_deb <- as.POSIXct(paste0(substr(digits, 1, 8), "0000"), format = "%Y%m%d%H%M", tz = "UTC")
    }
    evt_code <- paste0("Evts", substr(digits, 1, 6))
  } else {
    # Pluie statistique / SHYREG / HIST : garder le nom avant _AMC / tag
    evt_code <- sub("_AMC[1-3].*$", "", base, ignore.case = TRUE)
    evt_code <- sub(paste0("^", gsub("([\\W])", "\\\\\\1", nom_secteur, perl = TRUE), "_?"), "", evt_code)
  }

  # 2) Tag FPROD + AMC + source pluie pour la legende
  tag_pat <- "_(SCSCSWI[0-9]*|SCSSWI[0-9]*|SCSC|SCS|GAPONDSWI[0-9]*|GAPOND|GASWI[0-9]*|GA)$"
  m_tag <- regmatches(base, regexpr(tag_pat, base, perl = TRUE))
  has_tag <- length(m_tag) == 1 && nzchar(m_tag)
  tag <- if (has_tag) sub("^_", "", m_tag) else "STD"

  m_amc <- regmatches(base, regexpr("_AMC[1-3]", base, ignore.case = TRUE))
  amc_txt <- if (length(m_amc) == 1 && nzchar(m_amc)) toupper(sub("^_", "", m_amc)) else ""

  # Source pluie courte si presente (ex: EDFADAPT_5min, COMPEH15min, ANTLPJ1-60-15_15min)
  base_notag <- sub(tag_pat, "", base, perl = TRUE)
  src_pluie <- ""
  m_src <- regmatches(base_notag, regexpr("_Evt_(.+?)(?:_J[0-9]+_|$)", base_notag, perl = TRUE))
  if (length(m_src) == 1 && nzchar(m_src)) {
    src_pluie <- sub("^_Evt_", "", m_src)
    src_pluie <- sub("_J[0-9]+_$", "", src_pluie)
  }

  parts_v <- character(0)
  if (tag %in% c("SCS", "SCSC", "STD") && nzchar(amc_txt)) parts_v <- c(parts_v, amc_txt)
  if (nzchar(src_pluie)) parts_v <- c(parts_v, src_pluie)
  parts_v <- c(parts_v, tag)
  variante <- paste(parts_v, collapse = "_")

  list(
    date_deb  = date_deb,
    evt_code  = evt_code,
    variante  = variante,
    amc       = amc_txt,
    fprod     = tag,
    src_pluie = src_pluie
  )
}

#' Lit un fichier *SC.txt au format Cartino2D (9 colonnes)
c2d_read_sc_cartino <- function(filepath, date_deb) {
  cl_names <- c("nom", "numsec", "Time", "Q", "Zmoy", "Zmax", "Zmin", "Hmax", "Htot")
  tab <- tryCatch(
    utils::read.table(filepath, header = FALSE, sep = "", skip = 2, col.names = cl_names,
                      stringsAsFactors = FALSE, fill = TRUE),
    error = function(e) NULL
  )
  if (is.null(tab) || nrow(tab) == 0) return(NULL)

  tab$Time <- suppressWarnings(as.numeric(tab$Time))
  tab$Q    <- abs(suppressWarnings(as.numeric(tab$Q)))
  tab$nom  <- as.character(tab$nom)
  tab <- tab[is.finite(tab$Time) & is.finite(tab$Q) & tab$Time >= 60, c("nom", "Time", "Q"), drop = FALSE]
  if (nrow(tab) == 0) return(NULL)

  tab$DATE <- date_deb + tab$Time
  tab
}

#' Fonction principale independante de comparaison des scenarios (JPG + CSV + HTML)
c2d_comparaison_scenarios <- function(dsnlayer, dsnlayerC, contour = NULL) {
  nom_secteur <- basename(dsnlayerC)
  message("[COMPA] Demarrage comparaison des scenarios : ", nom_secteur)

  sc_files <- list.files(dsnlayerC, pattern = "SC\\.txt$", full.names = TRUE)
  if (length(sc_files) == 0) {
    message("[COMPA] Aucun fichier *SC.txt trouve dans ", dsnlayerC)
    return(invisible(NULL))
  }

  dir_compa <- file.path(dsnlayerC, "Comparaison_Scenarios")
  dir_img   <- file.path(dir_compa, "jpg")
  dir.create(dir_img, recursive = TRUE, showWarnings = FALSE)

  # 1. Charger SectControl_Select (correspondance ID -> NOM + geometries WGS84)
  sc_sf <- NULL
  id_to_nom <- NULL
  path_sc <- if (exists("c2d_find_vec", mode = "function")) {
    c2d_find_vec(dsnlayerC, "SectControl_Select")
  } else {
    file.path(dsnlayerC, "SectControl_Select.gpkg")
  }
  if (!is.null(path_sc) && file.exists(path_sc)) {
    sc_sf <- tryCatch(sf::st_read(path_sc, quiet = TRUE), error = function(e) NULL)
    if (!is.null(sc_sf) && "ID" %in% names(sc_sf)) {
      sc_sf$ID <- as.character(sc_sf$ID)
      if (!("NOM" %in% names(sc_sf))) sc_sf$NOM <- sc_sf$ID
      sc_sf$NOM <- as.character(sc_sf$NOM)
      id_to_nom <- stats::setNames(sc_sf$NOM, sc_sf$ID)
    }
  }

  # 2. Lecture de tous les *SC.txt disponibles
  records <- list()
  for (f in sc_files) {
    meta <- c2d_parse_sc_meta(f, nom_secteur)
    tab  <- c2d_read_sc_cartino(f, meta$date_deb)
    if (is.null(tab) || nrow(tab) == 0) next

    # Associer ID -> NOM si SectControl_Select disponible
    sec_nom <- if (!is.null(id_to_nom)) {
      mapped <- unname(id_to_nom[tab$nom])
      ifelse(is.na(mapped) | !nzchar(mapped), tab$nom, mapped)
    } else {
      tab$nom
    }

    records[[length(records) + 1L]] <- data.frame(
      FICHIER     = basename(f),
      EVENEMENT   = meta$evt_code,
      VARIANTE    = meta$variante,
      SECTION_ID  = tab$nom,
      SECTION_NOM = sec_nom,
      DATE        = tab$DATE,
      TIME_H      = tab$Time / 3600,
      Q           = tab$Q,
      stringsAsFactors = FALSE
    )
  }

  if (length(records) == 0) {
    message("[COMPA] Aucune donnee exploitable dans les *SC.txt.")
    return(invisible(NULL))
  }

  all_df <- do.call(rbind, records)
  evts_u <- sort(unique(all_df$EVENEMENT))
  secs_u <- sort(unique(all_df$SECTION_NOM))

  # Dossier d'observations optionnel (_SectionsControles/<NOMPOST>)
  nompost <- if (!is.null(contour) && "NOMPOST" %in% names(contour)) as.character(contour$NOMPOST[1]) else basename(dirname(dsnlayerC))
  dsnscobs <- file.path(dsnlayer, "_SectionsControles", nompost)
  sc_list_obs <- if (dir.exists(dsnscobs)) list.files(dsnscobs, pattern = "_Q\\.csv$", full.names = TRUE) else character(0)

  # Palette lisible et stable par variante
  base_cols <- c("#e41a1c", "#377eb8", "#4daf4a", "#984ea3", "#ff7f00",
                 "#a65628", "#f781bf", "#1b9e77", "#d95f02", "#7570b3")
  base_ltys <- c("dashed", "dotted", "dotdash", "longdash", "twodash", "solid")

  # 3. Generation des graphiques JPG (style Obs_sim) + synthese CSV
  synthese_list <- list()
  img_map <- list()

  for (ev in evts_u) {
    img_map[[ev]] <- list()
    df_ev <- all_df[all_df$EVENEMENT == ev, , drop = FALSE]

    for (sc_nom in sort(unique(df_ev$SECTION_NOM))) {
      df_sub <- df_ev[df_ev$SECTION_NOM == sc_nom, , drop = FALSE]
      if (nrow(df_sub) == 0) next

      # Dedupliquer proprement si deux fichiers distincts avaient la meme etiquette VARIANTE
      f_var_map <- unique(df_sub[, c("FICHIER", "VARIANTE"), drop = FALSE])
      if (any(duplicated(f_var_map$VARIANTE))) {
        f_var_map$VARIANTE <- make.unique(f_var_map$VARIANTE, sep = "_")
        df_sub$VARIANTE <- f_var_map$VARIANTE[match(df_sub$FICHIER, f_var_map$FICHIER)]
      }

      # Synthese Qmax / Tpic par variante
      vars_u <- sort(unique(df_sub$VARIANTE))
      for (v in vars_u) {
        dv <- df_sub[df_sub$VARIANTE == v, , drop = FALSE]
        idx_m <- which.max(dv$Q)
        synthese_list[[length(synthese_list) + 1L]] <- data.frame(
          EVENEMENT = ev, SECTION = sc_nom, VARIANTE = v,
          QMAX_M3S = round(dv$Q[idx_m], 3),
          TPIC_H   = round(dv$TIME_H[idx_m], 2),
          DATE_PIC = format(dv$DATE[idx_m], "%Y-%m-%d %H:%M"),
          stringsAsFactors = FALSE
        )
      }

      # Charger Observation si disponible pour cette section et periode
      df_obs <- NULL
      if (length(sc_list_obs) > 0) {
        f_obs <- grep(paste0(sc_nom, "_Q\\.csv$"), sc_list_obs, value = TRUE)
        if (length(f_obs) > 0) {
          ob <- tryCatch(utils::read.csv(f_obs[1], stringsAsFactors = FALSE), error = function(e) NULL)
          if (!is.null(ob) && ncol(ob) >= 2) {
            d_obs <- as.POSIXct(ifelse(grepl(" ", ob[[1]]), ob[[1]], paste(ob[[1]], "00:00:00")), tz = "UTC")
            q_obs <- abs(suppressWarnings(as.numeric(ob[[2]])))
            ok_o <- !is.na(d_obs) & is.finite(q_obs) & d_obs >= min(df_sub$DATE) & d_obs <= max(df_sub$DATE)
            if (any(ok_o)) {
              df_obs <- data.frame(FICHIER = "Observation", DATE = d_obs[ok_o], Q = q_obs[ok_o], VARIANTE = "Observation", stringsAsFactors = FALSE)
            }
          }
        }
      }

      # Nom & titre conformes a Obs_sim : <SECTION>_<SECTEUR>_<EvtsYYYYMM>.jpg
      titre_fig <- paste0(sc_nom, "_", nom_secteur, "_", ev)
      img_fname <- paste0(gsub("[^A-Za-z0-9_-]", "_", titre_fig), ".jpg")
      img_rel   <- file.path("jpg", img_fname)
      img_abs   <- file.path(dir_compa, img_rel)

      col_vals <- stats::setNames(base_cols[((seq_along(vars_u) - 1L) %% length(base_cols)) + 1L], vars_u)
      lty_vals <- stats::setNames(base_ltys[((seq_along(vars_u) - 1L) %% length(base_ltys)) + 1L], vars_u)
      lwd_vals <- stats::setNames(rep(0.85, length(vars_u)), vars_u)

      df_plot <- df_sub[, c("FICHIER", "DATE", "Q", "VARIANTE")]
      if (!is.null(df_obs)) {
        df_plot <- rbind(df_obs, df_plot)
        col_vals <- c("Observation" = "blue", col_vals)
        lty_vals <- c("Observation" = "solid", lty_vals)
        lwd_vals <- c("Observation" = 1.6, lwd_vals)
        df_plot$VARIANTE <- factor(df_plot$VARIANTE, levels = c("Observation", vars_u))
      } else {
        df_plot$VARIANTE <- factor(df_plot$VARIANTE, levels = vars_u)
      }
      df_plot <- df_plot[order(df_plot$FICHIER, df_plot$DATE), , drop = FALSE]

      p <- ggplot2::ggplot(df_plot, ggplot2::aes(x = DATE, y = Q, group = FICHIER, color = VARIANTE, linetype = VARIANTE, linewidth = VARIANTE)) +
        ggplot2::geom_line() +
        ggplot2::scale_color_manual(values = col_vals) +
        ggplot2::scale_linetype_manual(values = lty_vals) +
        ggplot2::scale_linewidth_manual(values = lwd_vals) +
        ggplot2::scale_x_datetime(date_labels = "%Y-%m-%d %H:%M") +
        ggplot2::expand_limits(y = 0) +
        ggplot2::labs(
          title = titre_fig,
          x     = "Date",
          y     = "Q m3/s",
          color = NULL, linetype = NULL, linewidth = NULL
        ) +
        ggplot2::theme_bw(base_size = 12) +
        ggplot2::theme(
          plot.title           = ggplot2::element_text(hjust = 0.5, face = "bold", size = 12.5),
          panel.grid.minor     = ggplot2::element_blank(),
          panel.grid.major     = ggplot2::element_line(color = "#efefef"),
          legend.position      = c(0.98, 0.98),
          legend.justification = c(1, 1),
          legend.background    = ggplot2::element_rect(fill = ggplot2::alpha("white", 0.8), color = NA),
          legend.key.width     = grid::unit(1.4, "cm")
        )

      ggplot2::ggsave(filename = img_abs, plot = p, width = 11, height = 7, dpi = 130, bg = "white")
      img_map[[ev]][[sc_nom]] <- gsub("\\\\", "/", img_rel)
      # Indexer aussi par ID si different de NOM
      sc_id_val <- unique(df_sub$SECTION_ID)[1]
      if (!is.na(sc_id_val) && sc_id_val != sc_nom) {
        img_map[[ev]][[sc_id_val]] <- gsub("\\\\", "/", img_rel)
      }
    }
  }

  if (length(synthese_list) > 0) {
    syn_df <- do.call(rbind, synthese_list)
    utils::write.csv2(syn_df, file.path(dir_compa, "Synthese_Qmax_Scenarios.csv"), row.names = FALSE)
  }

  # 4. Carte HTML interactive legere (Leaflet)
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    message("[COMPA] JPG generes (", length(evts_u), " evenement(s)), jsonlite requis pour la carte HTML.")
    return(invisible(dir_compa))
  }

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

  sc_features <- list()
  if (!is.null(sc_sf) && nrow(sc_sf) > 0) {
    sc_wgs <- tryCatch(sf::st_transform(sc_sf, 4326), error = function(e) NULL)
    if (!is.null(sc_wgs)) {
      for (k in seq_len(nrow(sc_wgs))) {
        pts <- sf::st_coordinates(sc_wgs[k, ])
        coords_ll <- lapply(seq_len(nrow(pts)), function(r) c(pts[r, "Y"], pts[r, "X"]))
        sc_features[[length(sc_features) + 1L]] <- list(
          id     = sc_wgs$ID[k],
          nom    = sc_wgs$NOM[k],
          coords = coords_ll
        )
      }
    }
  }

  html_path <- file.path(dir_compa, "Comparaison_Scenarios.html")
  html_lines <- c(
    '<!DOCTYPE html>',
    '<html lang="fr"><head><meta charset="utf-8"/>',
    paste0('<title>Comparaison Scénarios — ', nom_secteur, '</title>'),
    '<link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css"/>',
    '<script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>',
    '<style>',
    '  html, body, #map { height: 100%; margin: 0; font-family: Arial, sans-serif; }',
    '  .ctrl-box { position: absolute; top: 10px; right: 10px; z-index: 1000; background: #fff; padding: 10px 12px; border-radius: 6px; box-shadow: 0 2px 8px rgba(0,0,0,0.25); max-width: 380px; }',
    '  .ctrl-box select { width: 100%; margin-top: 6px; padding: 4px; }',
    '  .sc-tooltip { max-width: 520px; }',
    '  .sc-tooltip img { width: 480px; height: auto; display: block; margin-top: 4px; border: 1px solid #ddd; }',
    '</style></head><body>',
    '<div id="map"></div>',
    '<div class="ctrl-box">',
    paste0('  <strong>', nom_secteur, '</strong><br/>'),
    '  <small>Survoler une section = aperçu | Double-clic = ouvrir en grand</small>',
    '  <select id="evtSelect"></select>',
    '</div>',
    '<script>',
    paste0('const CENTER = [', center_lat, ', ', center_lon, '];'),
    paste0('const CONTOUR_GJ = ', contour_geojson, ';'),
    paste0('const SC_LIST = ', jsonlite::toJSON(sc_features, auto_unbox = TRUE), ';'),
    paste0('const IMG_MAP = ', jsonlite::toJSON(img_map, auto_unbox = TRUE), ';'),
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
    'function findImg(evt, sc) {',
    '  const m = IMG_MAP[evt] || {};',
    '  return m[sc.nom] || m[sc.id] || null;',
    '}',
    'function renderSC() {',
    '  scLayer.clearLayers();',
    '  const evt = sel.value;',
    '  SC_LIST.forEach(sc => {',
    '    const img = findImg(evt, sc);',
    '    const line = L.polyline(sc.coords, { color: img ? "#dc2626" : "#6b7280", weight: 5 }).addTo(scLayer);',
    '    const html = img',
    '      ? `<div class="sc-tooltip"><b>${sc.nom}</b><br/><small>Double-clic pour ouvrir en grand</small><img src="${img}"/></div>`',
    '      : `<div><b>${sc.nom}</b><br/>Aucun graphique pour cet événement</div>`;',
    '    line.bindTooltip(html, { sticky: true, direction: "auto", opacity: 0.97 });',
    '    if (img) line.on("dblclick", () => window.open(img, "_blank"));',
    '  });',
    '}',
    'sel.addEventListener("change", renderSC);',
    'renderSC();',
    '</script></body></html>'
  )
  writeLines(html_lines, html_path, useBytes = TRUE)

  message("[COMPA] Terminé : ", length(evts_u), " événement(s), ", length(secs_u),
          " section(s) -> ", html_path)
  invisible(list(dir = dir_compa, html = html_path, img_map = img_map))
}
