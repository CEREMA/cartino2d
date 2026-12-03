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

  dir_compa  <- file.path(dsnlayerC, "Comparaison_Scenarios")
  dir_img    <- file.path(dir_compa, "jpg")
  dir_plotly <- file.path(dir_compa, "plotly")
  dir.create(dir_img,    recursive = TRUE, showWarnings = FALSE)
  dir.create(dir_plotly, recursive = TRUE, showWarnings = FALSE)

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

  # Dossier d'observations optionnel (_SectionsControles/<NOMPOST>) + dossier SectCont
  nompost <- if (!is.null(contour) && "NOMPOST" %in% names(contour)) as.character(contour$NOMPOST[1]) else basename(dirname(dsnlayerC))
  dsnscobs <- file.path(dsnlayer, "_SectionsControles", nompost)
  dir_sectcont <- if (!is.null(contour) && "SectCont" %in% names(contour) && !is.na(contour$SectCont[1]) && nzchar(as.character(contour$SectCont[1]))) {
    dirname(as.character(contour$SectCont[1]))
  } else ""

  # Helper : charge l'observation locale (*_Q.csv) ou la telecharge via FILINO_LitOFB si absente
  # Requete OFB sur [date_min, date_max + 2 jours], mais retour recadre strictement sur [date_min, date_max]
  c2d_get_obs_q <- function(sc_nom, date_min, date_max) {
    read_obs_csv <- function(f) {
      ob <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
      if (is.null(ob) || ncol(ob) < 2) return(NULL)
      d_obs <- as.POSIXct(ifelse(grepl(" ", ob[[1]]), ob[[1]], paste(ob[[1]], "00:00:00")), tz = "UTC")
      q_obs <- abs(suppressWarnings(as.numeric(ob[[2]])))
      ok_o <- !is.na(d_obs) & is.finite(q_obs) & d_obs >= date_min & d_obs <= date_max
      if (!any(ok_o)) return(NULL)
      data.frame(FICHIER = "Observation", DATE = d_obs[ok_o], Q = q_obs[ok_o], VARIANTE = "Observation", stringsAsFactors = FALSE)
    }

    # 1) Verifier les CSV locaux existants
    cand_dirs <- unique(c(dsnscobs, dir_sectcont))
    cand_dirs <- cand_dirs[nzchar(cand_dirs) & dir.exists(cand_dirs)]
    for (cd in cand_dirs) {
      f_local <- file.path(cd, paste0(sc_nom, "_Q.csv"))
      if (file.exists(f_local)) {
        res_loc <- read_obs_csv(f_local)
        if (!is.null(res_loc)) return(res_loc)
      }
    }

    # 2) Sinon, telechargement automatique via FILINO_LitOFB si le nom contient un code station Banque Hydro
    if (!grepl("^Bh[A-Z0-9]{8,10}Bnbv", sc_nom) || grepl("^BhBnbv", sc_nom)) return(NULL)
    cd_st <- substr(sub("Bnbv.*", "", sc_nom), 3, 20)
    if (!exists("FILINO_LitOFB", mode = "function")) return(NULL)

    # S'assurer que NomStHydro est defini pour FILINO_LitOFB (cache local des archives .tar)
    if (!exists("NomStHydro", inherits = TRUE)) {
      dir_hyd <- "C:/BDD/HYDROMETRIE"
      if (!dir.exists(dir_hyd)) dir.create(dir_hyd, recursive = TRUE, showWarnings = FALSE)
      assign("NomStHydro", file.path(dir_hyd, "stations.gpkg"), envir = .GlobalEnv)
    }

    res_ofb <- tryCatch({
      # Eviter 00:00:00 pile (bug ymd_hms dans FILINO_LitOFB : bugdedatemettre00:00:01)
      d1_ofb <- date_min + 61
      d2_ofb <- date_max + 2 * 86400 + 61
      message("[COMPA][OBS] Telechargement OFB pour ", cd_st, " (", format(d1_ofb, "%Y-%m-%d %H:%M:%S"), " -> ", format(d2_ofb, "%Y-%m-%d %H:%M:%S"), ")")
      out <- FILINO_LitOFB(cd_st, c(d1_ofb, d2_ofb), 3600 * 24, NULL)
      if (length(out) >= 2 && is.data.frame(out[[2]]) && nrow(out[[2]]) > 0 && "debit_m3_s" %in% names(out[[2]])) {
        hd <- out[[2]]
        d_raw <- as.POSIXct(hd$dtmesure, tz = "UTC")
        q_raw <- abs(suppressWarnings(as.numeric(hd$debit_m3_s)))
        ok_r <- !is.na(d_raw) & is.finite(q_raw)
        if (any(ok_r)) {
          # Sauvegarder en cache CSV (_SectionsControles/<NOMPOST>/<sc_nom>_Q.csv)
          if (!dir.exists(dsnscobs)) dir.create(dsnscobs, recursive = TRUE, showWarnings = FALSE)
          f_cache <- file.path(dsnscobs, paste0(sc_nom, "_Q.csv"))
          df_exp <- data.frame(Date = format(d_raw[ok_r], "%Y-%m-%d %H:%M:%S"),
                               Q    = q_raw[ok_r],
                               nom  = paste0(sc_nom, "_obs"),
                               stringsAsFactors = FALSE)
          if (file.exists(f_cache)) {
            old_c <- tryCatch(utils::read.csv(f_cache, stringsAsFactors = FALSE), error = function(e) NULL)
            if (!is.null(old_c) && ncol(old_c) >= 3) {
              names(old_c)[1:3] <- c("Date", "Q", "nom")
              df_exp <- rbind(old_c[, 1:3], df_exp)
              df_exp <- df_exp[!duplicated(df_exp$Date), , drop = FALSE]
            }
          }
          utils::write.csv(df_exp, f_cache, row.names = FALSE)
          ok_win <- d_raw[ok_r] >= date_min & d_raw[ok_r] <= date_max
          if (any(ok_win)) {
            return(data.frame(FICHIER = "Observation", DATE = d_raw[ok_r][ok_win], Q = q_raw[ok_r][ok_win],
                              VARIANTE = "Observation", stringsAsFactors = FALSE))
          }
        }
      }
      NULL
    }, error = function(e) {
      message("[COMPA][OBS] Indisponible pour ", cd_st, " : ", conditionMessage(e))
      NULL
    })
    res_ofb
  }

  # Palette lisible et stable par variante
  base_cols <- c("#e41a1c", "#377eb8", "#4daf4a", "#984ea3", "#ff7f00",
                 "#a65628", "#f781bf", "#1b9e77", "#d95f02", "#7570b3")
  base_ltys <- c("dashed", "dotted", "dotdash", "longdash", "twodash", "solid")

  # 3. Generation des graphiques JPG (style Obs_sim) + petits HTML Plotly (~20 Ko) + CSV
  synthese_list <- list()
  img_map    <- list()
  plotly_map <- list()

  for (ev in evts_u) {
    img_map[[ev]]    <- list()
    plotly_map[[ev]] <- list()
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

      # Charger Observation (locale ou telechargee automatiquement via FILINO_LitOFB)
      # Recadree strictement sur la fenetre de la simulation [min(DATE), max(DATE)]
      df_obs <- c2d_get_obs_q(sc_nom, min(df_sub$DATE), max(df_sub$DATE))
      if (!is.null(df_obs) && nrow(df_obs) > 0) {
        idx_mo <- which.max(df_obs$Q)
        synthese_list[[length(synthese_list) + 1L]] <- data.frame(
          EVENEMENT = ev, SECTION = sc_nom, VARIANTE = "Observation",
          QMAX_M3S = round(df_obs$Q[idx_mo], 3),
          TPIC_H   = round(as.numeric(difftime(df_obs$DATE[idx_mo], min(df_sub$DATE), units = "hours")), 2),
          DATE_PIC = format(df_obs$DATE[idx_mo], "%Y-%m-%d %H:%M"),
          stringsAsFactors = FALSE
        )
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

      # Generer le petit HTML Plotly individuel (~10-30 Ko, Plotly.js via CDN)
      pl_rel <- file.path("plotly", paste0(gsub("[^A-Za-z0-9_-]", "_", titre_fig), ".html"))
      pl_abs <- file.path(dir_compa, pl_rel)
      if (requireNamespace("jsonlite", quietly = TRUE)) {
        traces_pl <- list()
        for (lv in levels(df_plot$VARIANTE)) {
          dlv <- df_plot[as.character(df_plot$VARIANTE) == lv, , drop = FALSE]
          if (nrow(dlv) == 0) next
          traces_pl[[length(traces_pl) + 1L]] <- list(
            name  = lv,
            x     = format(dlv$DATE, "%Y-%m-%d %H:%M:%S"),
            y     = round(dlv$Q, 3),
            color = unname(col_vals[lv]),
            width = if (lv == "Observation") 3 else 1.8
          )
        }
        pl_lines <- c(
          '<!DOCTYPE html><html lang="fr"><head><meta charset="utf-8"/>',
          paste0('<title>', titre_fig, '</title>'),
          '<script src="https://cdn.plot.ly/plotly-2.32.0.min.js"></script>',
          '<style>html,body,#chart{height:100%;margin:0;font-family:Arial,sans-serif;}</style></head><body>',
          '<div id="chart"></div><script>',
          paste0('const RAW=', jsonlite::toJSON(traces_pl, auto_unbox = TRUE), ';'),
          'const traces=RAW.map(t=>({x:t.x,y:t.y,name:t.name,type:"scatter",mode:"lines",line:{color:t.color,width:t.width}}));',
          paste0('Plotly.newPlot("chart",traces,{title:', jsonlite::toJSON(titre_fig, auto_unbox = TRUE), ',xaxis:{title:"Date"},yaxis:{title:"Q m3/s",rangemode:"tozero"},hovermode:"x unified"},{responsive:true});'),
          '</script></body></html>'
        )
        writeLines(pl_lines, pl_abs, useBytes = TRUE)
        plotly_map[[ev]][[sc_nom]] <- gsub("\\\\", "/", pl_rel)
      }

      # Indexer aussi par ID si different de NOM
      sc_id_val <- unique(df_sub$SECTION_ID)[1]
      if (!is.na(sc_id_val) && sc_id_val != sc_nom) {
        img_map[[ev]][[sc_id_val]]    <- gsub("\\\\", "/", img_rel)
        if (!is.null(plotly_map[[ev]][[sc_nom]])) {
          plotly_map[[ev]][[sc_id_val]] <- plotly_map[[ev]][[sc_nom]]
        }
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
    paste0('const PLOTLY_MAP = ', jsonlite::toJSON(plotly_map, auto_unbox = TRUE), ';'),
    paste0('const EVTS = ', jsonlite::toJSON(evts_u, auto_unbox = FALSE), ';'),
    'const map = L.map("map", { doubleClickZoom: false }).setView(CENTER, 12);',
    'const ignPlan = L.tileLayer("https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=GEOGRAPHICALGRIDSYSTEMS.PLANIGNV2&STYLE=normal&FORMAT=image/png&TILEMATRIXSET=PM&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}", { attribution: "IGN Plan v2", maxZoom: 19 }).addTo(map);',
    'const ignOrtho = L.tileLayer("https://data.geopf.fr/wmts?SERVICE=WMTS&REQUEST=GetTile&VERSION=1.0.0&LAYER=ORTHOIMAGERY.ORTHOPHOTOS&STYLE=normal&FORMAT=image/jpeg&TILEMATRIXSET=PM&TILEMATRIX={z}&TILEROW={y}&TILECOL={x}", { attribution: "IGN Ortho", maxZoom: 19 });',
    'const carto = L.tileLayer("https://{s}.basemaps.cartocdn.com/rastertiles/voyager/{z}/{x}/{y}{r}.png", { attribution: "CARTO", maxZoom: 19 });',
    'L.control.layers({ "Plan IGN v2": ignPlan, "Ortho IGN": ignOrtho, "CARTO Voyager": carto }, null, { position: "topleft" }).addTo(map);',
    'if (CONTOUR_GJ) {',
    '  const cl = L.geoJSON(CONTOUR_GJ, { style: { color: "#1d4ed8", weight: 2, fillOpacity: 0.06 } }).addTo(map);',
    '  map.fitBounds(cl.getBounds());',
    '}',
    'const sel = document.getElementById("evtSelect");',
    'EVTS.forEach(e => { const o = document.createElement("option"); o.value = e; o.textContent = e; sel.appendChild(o); });',
    'let scLayer = L.layerGroup().addTo(map);',
    'function findInMap(mapObj, evt, sc) {',
    '  const m = mapObj[evt] || {};',
    '  return m[sc.nom] || m[sc.id] || null;',
    '}',
    'function renderSC() {',
    '  scLayer.clearLayers();',
    '  const evt = sel.value;',
    '  SC_LIST.forEach(sc => {',
    '    const img = findInMap(IMG_MAP, evt, sc);',
    '    const pl  = findInMap(PLOTLY_MAP, evt, sc);',
    '    const line = L.polyline(sc.coords, { color: img ? "#dc2626" : "#6b7280", weight: 5 }).addTo(scLayer);',
    '    const html = img',
    '      ? `<div class="sc-tooltip"><b>${sc.nom}</b><br/><small>Double-clic pour ouvrir le Plotly interactif</small><img src="${img}"/></div>`',
    '      : `<div><b>${sc.nom}</b><br/>Aucun graphique pour cet événement</div>`;',
    '    line.bindTooltip(html, { sticky: true, direction: "auto", opacity: 0.97 });',
    '    if (pl || img) line.on("dblclick", () => window.open(pl || img, "_blank"));',
    '  });',
    '}',
    'sel.addEventListener("change", renderSC);',
    'renderSC();',
    '</script></body></html>'
  )
  writeLines(html_lines, html_path, useBytes = TRUE)

  # 5. GeoPackage + Projet QGIS pret a l'emploi (survol JPG + action ouverture Plotly)
  gpkg_qgis <- file.path(dir_compa, "Comparaison_Scenarios.gpkg")
  qgs_path  <- file.path(dir_compa, "Comparaison_Scenarios.qgs")
  if (!is.null(sc_sf) && nrow(sc_sf) > 0) {
    sc_out <- sc_sf
    img_first <- character(nrow(sc_out))
    pl_first  <- character(nrow(sc_out))
    tip_html  <- character(nrow(sc_out))
    for (k in seq_len(nrow(sc_out))) {
      sn <- sc_out$NOM[k]
      si <- sc_out$ID[k]
      imgs_k <- character(0)
      for (ev in evts_u) {
        im <- img_map[[ev]][[sn]]
        if (is.null(im)) im <- img_map[[ev]][[si]]
        pl <- plotly_map[[ev]][[sn]]
        if (is.null(pl)) pl <- plotly_map[[ev]][[si]]
        if (!is.null(im)) {
          abs_im <- normalizePath(file.path(dir_compa, im), winslash = "/", mustWork = FALSE)
          imgs_k <- c(imgs_k, paste0("<b>", ev, "</b><br/><img src='file:///", abs_im, "' width='480'/><br/>"))
          if (!nzchar(img_first[k])) img_first[k] <- abs_im
        }
        if (!is.null(pl) && !nzchar(pl_first[k])) {
          pl_first[k] <- normalizePath(file.path(dir_compa, pl), winslash = "/", mustWork = FALSE)
        }
      }
      tip_html[k] <- if (length(imgs_k) > 0) paste0("<h3>", sn, "</h3>", paste(imgs_k, collapse = "")) else paste0("<h3>", sn, "</h3>Aucun graphique")
    }
    sc_out$IMG_JPG     <- img_first
    sc_out$PLOTLY_HTML <- pl_first
    sc_out$HTML_TIP    <- tip_html
    if (file.exists(gpkg_qgis)) unlink(gpkg_qgis)
    sf::st_write(sc_out, dsn = gpkg_qgis, layer = "sections_controle", delete_layer = TRUE, quiet = TRUE)
    if (!is.null(path_cont) && file.exists(path_cont)) {
      cont_orig <- tryCatch(sf::st_read(path_cont, quiet = TRUE), error = function(e) NULL)
      if (!is.null(cont_orig)) {
        sf::st_write(cont_orig, dsn = gpkg_qgis, layer = "contour_secteur", append = TRUE, delete_layer = TRUE, quiet = TRUE)
      }
    }

    # Chercher un MNT local a afficher en fond dans QGIS
    mnt_cands <- list.files(dsnlayerC, pattern = "MNT.*\\.(tif|asc)$", full.names = TRUE, ignore.case = TRUE)
    mnt_file <- if (length(mnt_cands) > 0) normalizePath(mnt_cands[1], winslash = "/", mustWork = FALSE) else ""
    epsg_code <- tryCatch(sf::st_crs(sc_out)$epsg, error = function(e) 2154)
    if (is.null(epsg_code) || is.na(epsg_code)) epsg_code <- 2154

    mnt_tree <- if (nzchar(mnt_file)) {
      paste0('    <layer-tree-layer id="mnt_layer" name="MNT" checked="Qt::Checked" source="', mnt_file, '" providerKey="gdal"/>')
    } else ""
    mnt_xml <- if (nzchar(mnt_file)) {
      paste0(
        '    <maplayer type="raster" autoRefreshEnabled="0">\n',
        '      <id>mnt_layer</id>\n',
        '      <datasource>', mnt_file, '</datasource>\n',
        '      <layername>MNT</layername>\n',
        '      <provider>gdal</provider>\n',
        '    </maplayer>'
      )
    } else ""

    qgs_lines <- c(
      '<!DOCTYPE qgis PUBLIC "http://mrcc.com/qgis.dtd" "SYSTEM">',
      '<qgis version="3.34.0" projectname="Comparaison_Scenarios">',
      paste0('  <projectCrs><spatialrefsys><authid>EPSG:', epsg_code, '</authid></spatialrefsys></projectCrs>'),
      '  <layer-tree-group>',
      '    <layer-tree-layer id="sc_layer" name="Sections de controle" checked="Qt::Checked" source="./Comparaison_Scenarios.gpkg|layername=sections_controle" providerKey="ogr"/>',
      '    <layer-tree-layer id="cont_layer" name="Contour secteur" checked="Qt::Checked" source="./Comparaison_Scenarios.gpkg|layername=contour_secteur" providerKey="ogr"/>',
      mnt_tree,
      '  </layer-tree-group>',
      '  <projectlayers>',
      '    <maplayer type="vector" geometry="Line" autoRefreshEnabled="0">',
      '      <id>sc_layer</id>',
      '      <datasource>./Comparaison_Scenarios.gpkg|layername=sections_controle</datasource>',
      '      <layername>Sections de controle</layername>',
      '      <provider encoding="UTF-8">ogr</provider>',
      '      <mapTip enabled="1">[% "HTML_TIP" %]</mapTip>',
      '      <actions>',
      '        <actionsetting type="5" name="Ouvrir le graphique Plotly interactif" shortTitle="Plotly" capture="0" action="[% &quot;PLOTLY_HTML&quot; %]" isEnabledOnlyWhenEditable="0">',
      '          <actionScope id="Canvas"/><actionScope id="Feature"/>',
      '        </actionsetting>',
      '        <actionsetting type="5" name="Ouvrir le graphique JPG" shortTitle="JPG" capture="0" action="[% &quot;IMG_JPG&quot; %]" isEnabledOnlyWhenEditable="0">',
      '          <actionScope id="Canvas"/><actionScope id="Feature"/>',
      '        </actionsetting>',
      '      </actions>',
      '    </maplayer>',
      '    <maplayer type="vector" geometry="Polygon" autoRefreshEnabled="0">',
      '      <id>cont_layer</id>',
      '      <datasource>./Comparaison_Scenarios.gpkg|layername=contour_secteur</datasource>',
      '      <layername>Contour secteur</layername>',
      '      <provider encoding="UTF-8">ogr</provider>',
      '    </maplayer>',
      mnt_xml,
      '  </projectlayers>',
      '</qgis>'
    )
    writeLines(qgs_lines, qgs_path, useBytes = TRUE)
  }

  message("[COMPA] Terminé : ", length(evts_u), " événement(s), ", length(secs_u), " section(s)")
  message("  -> Carte Leaflet : ", html_path)
  message("  -> Plotly (~20Ko): ", dir_plotly)
  if (file.exists(qgs_path)) message("  -> Projet QGIS   : ", qgs_path)
  invisible(list(dir = dir_compa, html = html_path, plotly_dir = dir_plotly, qgs = qgs_path, img_map = img_map))
}
