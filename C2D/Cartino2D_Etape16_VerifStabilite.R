# ==============================================================================
# CARTINO2D - ETAPE 16 : VERIFICATION DE LA STABILITE DES CALCULS TELEMAC (EF/VF)
# ==============================================================================
# Analyse tous les fichiers .sortie des secteurs du fichier secteurs.gpkg,
# calcule des indicateurs de confiance sur la stabilite numerique,
# genere un GeoPackage de diagnostic (<secteurs>_verif_stabilite.gpkg)
# ainsi qu'une copie de reprise (<secteurs>_reprise.gpkg + .qml) avec
# STEP_PRE = 0 pour les secteurs juges instables.
# ==============================================================================

#' Analyse un fichier .sortie TELEMAC (EF ou VF) et retourne ses indicateurs
#'
#' @param fichier_sortie Chemin complet vers le fichier .sortie
#' @return data.frame d'une ligne avec les indicateurs de stabilite
analyser_sortie_telemac <- function(fichier_sortie) {
  lignes <- tryCatch(
    readLines(fichier_sortie, warn = FALSE, encoding = "latin1"),
    error = function(e) character(0)
  )

  nom_fichier <- basename(fichier_sortie)
  # Extraire le nom du scenario (.cas avant le timestamp _YYYY-MM-DD-...)
  scenario <- sub("\\.cas_.*$", "", nom_fichier)
  scenario <- sub("\\.sortie$", "", scenario)

  if (length(lignes) == 0) {
    return(data.frame(
      SCENARIO = scenario,
      FICHIER_SORTIE = nom_fichier,
      SCHEMA = "INCONNU",
      FIN_NORMALE = FALSE,
      HAS_PLANTE = FALSE,
      HAS_NAN_INF = FALSE,
      NB_MAX_ITER_SOLV = 0L,
      NB_POS_DEPTH_WARN = 0L,
      NB_DT_MIN_WARN = 0L,
      ERR_VOL_MAX = NA_real_,
      ERR_VOL_CUMUL = NA_real_,
      VOL_NEGATIF = FALSE,
      Q_SORTIE_MAX = NA_real_,
      VOL_AJOUTE = NA_real_,
      RATIO_Q_VOL = NA_real_,
      NB_PICS_Q = 0L,
      CONFIANCE = 0,
      STATUT = "INSTABLE",
      CAUSES = "Fichier .sortie vide ou illisible",
      stringsAsFactors = FALSE
    ))
  }

  # Detection schema EF vs VF
  is_vf <- any(grepl("FINITE VOLUME|VOLUMES FINIS|HLLC SCHEME|VOLFIN_GPU|SAINT-VENANT VF", lignes, ignore.case = TRUE))
  schema <- if (is_vf) "VF" else "EF"

  # 1. Fin normale & arrets brutaux
  fin_normale <- any(grepl("CORRECT END OF RUN|FIN NORMALE DU PROGRAMME", lignes, ignore.case = TRUE))
  has_plante <- any(grepl(
    "PLANTE: PROGRAM STOPPED|PROGRAM STOPPED AFTER AN ERROR|ABORTED THE JOB|SIGFPE|SIGSEGV|APPLICATION ABORTED",
    lignes, ignore.case = TRUE
  ))

  # 2. NaN / Inf / debordement numerique (******) sur lignes de calcul
  lignes_num <- lignes[grepl(
    "ITERATION|VOLUME|RELATIVE ERROR|FLUX BOUNDARY|GRACJG|PRECISION|TIME:|DT\\s*=|CFL",
    lignes, ignore.case = TRUE
  )]
  has_nan_inf <- any(grepl("\\bNaN\\b|\\bInfinity\\b|(?<![A-Za-z])-?Inf(?![A-Za-z])", lignes_num, perl = TRUE))
  has_overflow_stars <- any(grepl("\\*{5,}", lignes_num) & !grepl("^\\s*\\*+\\s*$", lignes_num) &
                              !grepl("HLLC|MEMORY|END OF|VOLFIN_GPU", lignes_num))

  # 3. Erreur relative en volume (instantanee et cumulee)
  err_vol_max <- NA_real_
  lignes_err <- lignes[grepl("RELATIVE ERROR IN VOLUME|ERREUR RELATIVE SUR LE VOLUME", lignes, ignore.case = TRUE)]
  if (length(lignes_err) > 0) {
    vals_str <- sub(".*:\\s*([+-]?[0-9.]+[EeDd]?[+-]?[0-9]*).*", "\\1", lignes_err)
    vals_str <- gsub("[Dd]", "E", vals_str)
    vals_num <- suppressWarnings(as.numeric(vals_str))
    vals_num <- vals_num[!is.na(vals_num)]
    if (length(vals_num) > 0) err_vol_max <- max(abs(vals_num))
  }

  err_vol_cumul <- NA_real_
  lignes_err_cum <- lignes[grepl("RELATIVE ERROR CUMULATED ON VOLUME|ERREUR RELATIVE CUMULEE", lignes, ignore.case = TRUE)]
  if (length(lignes_err_cum) > 0) {
    vals_str <- sub(".*:\\s*([+-]?[0-9.]+[EeDd]?[+-]?[0-9]*).*", "\\1", tail(lignes_err_cum, 1))
    vals_str <- gsub("[Dd]", "E", vals_str)
    val_num <- suppressWarnings(as.numeric(vals_str))
    if (!is.na(val_num)) err_vol_cumul <- abs(val_num)
  }

  # 4. Volume negatif dans le domaine
  vol_negatif <- FALSE
  lignes_vol <- lignes[grepl("VOLUME IN THE DOMAIN|VOLUME DANS LE DOMAINE", lignes, ignore.case = TRUE)]
  if (length(lignes_vol) > 0) {
    vals_str <- sub(".*:\\s*([+-]?[0-9.]+[EeDd]?[+-]?[0-9]*).*", "\\1", lignes_vol)
    vals_str <- gsub("[Dd]", "E", vals_str)
    vals_num <- suppressWarnings(as.numeric(vals_str))
    vals_num <- vals_num[!is.na(vals_num)]
    if (length(vals_num) > 0 && any(vals_num < -1e-3)) vol_negatif <- TRUE
  }

  # 5. Convergence solveur (EF)
  nb_max_iter_solv <- sum(grepl(
    "EXCEEDING MAXIMUM ITERATIONS|MAXIMUM NUMBER OF ITERATIONS REACHED|DEPASSEMENT DU NOMBRE MAXIMUM",
    lignes, ignore.case = TRUE
  ))

  # Hauteurs positives (EF) : avertissement si > 100 iterations ou echec
  nb_pos_depth_warn <- 0L
  lignes_pos <- lignes[grepl("POSITIVE DEPTHS", lignes, ignore.case = TRUE)]
  if (length(lignes_pos) > 0) {
    nb_pos_depth_warn <- sum(grepl("NOT OBTAINED|NON OBTENUES", lignes_pos, ignore.case = TRUE))
    iter_str <- sub(".*IN\\s+([0-9]+)\\s+ITERATIONS.*", "\\1", lignes_pos)
    iter_num <- suppressWarnings(as.integer(iter_str))
    nb_pos_depth_warn <- nb_pos_depth_warn + sum(!is.na(iter_num) & iter_num >= 100L)
  }

  # 6. Pas de temps trop petit / CFL (VF)
  nb_dt_min_warn <- sum(grepl(
    "TIME STEP TOO SMALL|PAS DE TEMPS TROP PETIT|COURANT NUMBER|CFL\\s*>",
    lignes, ignore.case = TRUE
  ))

  # 6b. Debit de sortie (FLUX BOUNDARY) et coherence avec le volume ajoute
  q_sortie_max <- NA_real_
  vol_ajoute <- NA_real_
  vol_init <- NA_real_
  vol_entre <- NA_real_
  ratio_q_vol <- NA_real_
  nb_pics_q <- 0L
  vol_sorti_incoherent <- FALSE

  extract_last_val <- function(pat) {
    ll <- lignes[grepl(pat, lignes, ignore.case = TRUE)]
    if (length(ll) == 0) return(NA_real_)
    s <- sub(".*:\\s*([+-]?[0-9.]+[EeDd]?[+-]?[0-9]*).*", "\\1", tail(ll, 1))
    suppressWarnings(as.numeric(gsub("[Dd]", "E", s)))
  }
  vol_init <- extract_last_val("INITIAL VOLUME|VOLUME INITIAL")
  vol_ajoute <- extract_last_val("VOLUME ADDED BY SOURCE TERM|VOLUME AJOUTE PAR TERME SOURCE")
  vol_entre <- extract_last_val("VOLUME THAT ENTERED THE DOMAIN|VOLUME ENTRE DANS LE DOMAINE")

  idx_flux <- grep("FLUX BOUNDARY|FLUX FRONTIERE", lignes, ignore.case = TRUE)
  if (length(idx_flux) > 0) {
    vals_flux_str <- sub(".*:\\s*([+-]?[0-9.]+[EeDd]?[+-]?[0-9]*).*", "\\1", lignes[idx_flux])
    vals_flux <- suppressWarnings(as.numeric(gsub("[Dd]", "E", vals_flux_str)))
    ok_f <- !is.na(vals_flux)
    idx_flux <- idx_flux[ok_f]
    vals_flux <- vals_flux[ok_f]

    if (length(vals_flux) > 0) {
      # Regrouper les frontieres d'un meme pas de temps (lignes consecutives)
      grp <- cumsum(c(TRUE, diff(idx_flux) > 2L))
      q_out_t <- tapply(vals_flux, grp, function(v) sum(abs(v[v < 0])))
      q_out_t <- as.numeric(q_out_t)
      q_sortie_max <- max(c(0, q_out_t, abs(vals_flux[vals_flux < 0])), na.rm = TRUE)

      # Detection de pics / oscillations brutales sur la serie Q_out(t)
      if (length(q_out_t) >= 5) {
        q_med <- stats::median(q_out_t[q_out_t > 0], na.rm = TRUE)
        if (!is.finite(q_med)) q_med <- 0
        seuil_saut <- max(100, 10 * q_med)
        dq <- abs(diff(q_out_t))
        nb_pics_q <- sum(dq > seuil_saut)
      }
    }
  }

  # Coherence debit de sortie vs volume disponible (initial + source)
  vol_dispo <- sum(c(if (is.finite(vol_init)) max(0, vol_init) else 0,
                     if (is.finite(vol_ajoute)) max(0, vol_ajoute) else 0))
  if (is.finite(q_sortie_max) && vol_dispo > 1000) {
    # Fraction du volume total disponible evacuee en 60 secondes au pic de debit
    ratio_q_vol <- (q_sortie_max * 60) / vol_dispo
  }
  if (is.finite(vol_entre) && vol_entre < 0 && vol_dispo > 1000) {
    if (abs(vol_entre) > 1.5 * vol_dispo) {
      vol_sorti_incoherent <- TRUE
    }
  }

  # 7. Calcul du score de confiance (0-100) et du statut
  score <- 100
  causes <- character(0)
  critique <- FALSE

  if (has_plante) {
    score <- score - 60
    critique <- TRUE
    causes <- c(causes, "PLANTE/Crash")
  }
  if (!fin_normale) {
    score <- score - 50
    critique <- TRUE
    causes <- c(causes, "Pas de fin normale")
  }
  if (has_nan_inf) {
    score <- score - 70
    critique <- TRUE
    causes <- c(causes, "NaN/Inf detecte")
  }
  if (has_overflow_stars) {
    score <- score - 40
    critique <- TRUE
    causes <- c(causes, "Debordement numerique (******)")
  }
  if (vol_negatif) {
    score <- score - 50
    critique <- TRUE
    causes <- c(causes, "Volume domaine negatif")
  }

  pire_err_vol <- suppressWarnings(max(c(err_vol_max, err_vol_cumul), na.rm = TRUE))
  if (!is.finite(pire_err_vol)) pire_err_vol <- NA_real_

  if (!is.na(pire_err_vol)) {
    if (pire_err_vol > 1e-2) {
      score <- score - 50
      critique <- TRUE
      causes <- c(causes, sprintf("Erreur volume > 1%% (%.2e)", pire_err_vol))
    } else if (pire_err_vol > 1e-4) {
      score <- score - 20
      causes <- c(causes, sprintf("Erreur volume moderee (%.2e)", pire_err_vol))
    }
  }

  if (nb_max_iter_solv >= 20L) {
    score <- score - 40
    critique <- TRUE
    causes <- c(causes, sprintf("Solveur max iter x%d", nb_max_iter_solv))
  } else if (nb_max_iter_solv > 0L) {
    score <- score - min(25, nb_max_iter_solv * 3)
    causes <- c(causes, sprintf("Solveur max iter x%d", nb_max_iter_solv))
  }

  if (nb_pos_depth_warn > 0L) {
    score <- score - min(30, nb_pos_depth_warn * 5)
    causes <- c(causes, sprintf("Hauteurs positives difficiles x%d", nb_pos_depth_warn))
  }

  if (nb_dt_min_warn > 0L) {
    score <- score - 40
    critique <- TRUE
    causes <- c(causes, sprintf("Pas de temps/CFL critique x%d", nb_dt_min_warn))
  }

  if (is.finite(q_sortie_max) && q_sortie_max > 10000) {
    score <- score - 50
    critique <- TRUE
    causes <- c(causes, sprintf("Debit sortie aberrant (%.0f m3/s)", q_sortie_max))
  }

  if (is.finite(ratio_q_vol) && ratio_q_vol > 1.0) {
    score <- score - 50
    critique <- TRUE
    causes <- c(causes, sprintf("Debit sortie incoherent vs volume (Qmax*60s/V=%.2f)", ratio_q_vol))
  } else if (is.finite(ratio_q_vol) && ratio_q_vol > 0.25) {
    score <- score - 20
    causes <- c(causes, sprintf("Debit sortie eleve vs volume (Qmax*60s/V=%.2f)", ratio_q_vol))
  }

  if (vol_sorti_incoherent) {
    score <- score - 50
    critique <- TRUE
    causes <- c(causes, "Volume sorti > 1.5x volume disponible")
  }

  if (nb_pics_q >= 3L) {
    score <- score - 40
    critique <- TRUE
    causes <- c(causes, sprintf("Oscillations debit sortie x%d", nb_pics_q))
  } else if (nb_pics_q > 0L) {
    score <- score - 15
    causes <- c(causes, sprintf("Pic debit sortie x%d", nb_pics_q))
  }

  score <- max(0, min(100, score))
  statut <- if (critique || score < 50) {
    "INSTABLE"
  } else if (score < 80) {
    "A_VERIFIER"
  } else {
    "STABLE"
  }

  data.frame(
    SCENARIO = scenario,
    FICHIER_SORTIE = nom_fichier,
    SCHEMA = schema,
    FIN_NORMALE = fin_normale,
    HAS_PLANTE = has_plante,
    HAS_NAN_INF = has_nan_inf,
    NB_MAX_ITER_SOLV = as.integer(nb_max_iter_solv),
    NB_POS_DEPTH_WARN = as.integer(nb_pos_depth_warn),
    NB_DT_MIN_WARN = as.integer(nb_dt_min_warn),
    ERR_VOL_MAX = err_vol_max,
    ERR_VOL_CUMUL = err_vol_cumul,
    VOL_NEGATIF = vol_negatif,
    Q_SORTIE_MAX = q_sortie_max,
    VOL_AJOUTE = vol_ajoute,
    RATIO_Q_VOL = ratio_q_vol,
    NB_PICS_Q = as.integer(nb_pics_q),
    CONFIANCE = as.numeric(score),
    STATUT = statut,
    CAUSES = if (length(causes) > 0) paste(causes, collapse = " ; ") else "OK",
    stringsAsFactors = FALSE
  )
}

#' Etape 16 : Verification globale de la stabilite des calculs TELEMAC
#'
#' @param dsnlayer Repertoire racine contenant le fichier secteurs.gpkg
#' @param nomlayerC Nom du fichier secteurs (ex: "Secteurs_Projet.gpkg")
#' @param EPSG Code EPSG du projet
#' @param inclure_a_verifier Si TRUE, met aussi STEP_PRE=0 pour les secteurs A_VERIFIER (defaut FALSE)
Etape16_VerifStabilite <- function(dsnlayer, nomlayerC, EPSG = 2154, inclure_a_verifier = FALSE) {
  cat("\n========================================================================\n")
  cat(" ETAPE 16 : VERIFICATION DE LA STABILITE DES CALCULS TELEMAC (.sortie)\n")
  cat("========================================================================\n")

  chemin_secteurs <- file.path(dsnlayer, nomlayerC)
  if (!file.exists(chemin_secteurs)) {
    stop("Fichier secteurs introuvable : ", chemin_secteurs)
  }

  secteurs_orig <- sf::st_read(chemin_secteurs, quiet = TRUE)
  if (is.na(sf::st_crs(secteurs_orig))) {
    sf::st_crs(secteurs_orig) <- sf::st_crs(EPSG)
  }

  n_sect <- nrow(secteurs_orig)
  cat(sprintf("Analyse de %d secteurs depuis : %s\n", n_sect, chemin_secteurs))

  # Colonnes de synthese par secteur
  stab_statut <- rep("NON_CALCULE", n_sect)
  stab_confiance <- rep(NA_real_, n_sect)
  nb_sortie <- integer(n_sect)
  nb_stable <- integer(n_sect)
  nb_averif <- integer(n_sect)
  nb_instable <- integer(n_sect)
  err_vol_max_sect <- rep(NA_real_, n_sect)
  q_sortie_max_sect <- rep(NA_real_, n_sect)
  scenarios_instables_txt <- rep("", n_sect)
  diagnostic_txt <- rep("", n_sect)

  liste_details <- list()

  for (i in seq_len(n_sect)) {
    nom_sect <- as.character(secteurs_orig$NOM[i])
    nom_post <- if ("NOMPOST" %in% names(secteurs_orig)) as.character(secteurs_orig$NOMPOST[i]) else ""

    # Chercher le dossier du secteur (NOMPOST/NOM ou directement NOM)
    candidats_dir <- unique(c(
      file.path(dsnlayer, nom_post, nom_sect),
      file.path(dsnlayer, nom_sect)
    ))
    dir_sect <- candidats_dir[dir.exists(candidats_dir)][1]

    if (is.na(dir_sect) || !dir.exists(dir_sect)) {
      diagnostic_txt[i] <- "Dossier secteur introuvable"
      next
    }

    fichiers_sortie <- list.files(dir_sect, pattern = "\\.sortie$", full.names = TRUE, recursive = FALSE)
    if (length(fichiers_sortie) == 0) {
      diagnostic_txt[i] <- "Aucun fichier .sortie"
      next
    }

    # Garder le .sortie le plus recent par scenario (.cas)
    scens <- sub("\\.cas_.*$", "", basename(fichiers_sortie))
    infos_f <- file.info(fichiers_sortie)
    ord_f <- order(infos_f$mtime, decreasing = TRUE)
    fichiers_sortie <- fichiers_sortie[ord_f]
    scens <- scens[ord_f]
    keep_idx <- !duplicated(scens)
    fichiers_sortie <- fichiers_sortie[keep_idx]

    res_list <- lapply(fichiers_sortie, analyser_sortie_telemac)
    res_df <- do.call(rbind, res_list)
    res_df$NOM <- nom_sect
    res_df$NOMPOST <- nom_post
    res_df <- res_df[, c("NOM", "NOMPOST", setdiff(names(res_df), c("NOM", "NOMPOST")))]

    liste_details[[length(liste_details) + 1]] <- res_df

    nb_sortie[i] <- nrow(res_df)
    nb_stable[i] <- sum(res_df$STATUT == "STABLE")
    nb_averif[i] <- sum(res_df$STATUT == "A_VERIFIER")
    nb_instable[i] <- sum(res_df$STATUT == "INSTABLE")
    stab_confiance[i] <- min(res_df$CONFIANCE, na.rm = TRUE)

    errs <- c(res_df$ERR_VOL_MAX, res_df$ERR_VOL_CUMUL)
    errs <- errs[is.finite(errs)]
    if (length(errs) > 0) err_vol_max_sect[i] <- max(errs)

    qs <- res_df$Q_SORTIE_MAX[is.finite(res_df$Q_SORTIE_MAX)]
    if (length(qs) > 0) q_sortie_max_sect[i] <- max(qs)

    if (nb_instable[i] > 0) {
      stab_statut[i] <- "INSTABLE"
    } else if (nb_averif[i] > 0) {
      stab_statut[i] <- "A_VERIFIER"
    } else {
      stab_statut[i] <- "STABLE"
    }

    ko_df <- res_df[res_df$STATUT != "STABLE", , drop = FALSE]
    if (nrow(ko_df) > 0) {
      scenarios_instables_txt[i] <- paste(ko_df$SCENARIO, collapse = " ; ")
      diagnostic_txt[i] <- paste(unique(ko_df$CAUSES), collapse = " | ")
    } else {
      diagnostic_txt[i] <- "OK"
    }
  }

  # 1. Construction et ecriture du GeoPackage de diagnostic
  base_nom <- tools::file_path_sans_ext(nomlayerC)
  gpkg_verif <- file.path(dsnlayer, paste0(base_nom, "_verif_stabilite.gpkg"))
  if (file.exists(gpkg_verif)) unlink(gpkg_verif)

  secteurs_verif <- secteurs_orig
  secteurs_verif$STAB_STATUT <- stab_statut
  secteurs_verif$STAB_CONFIANCE <- stab_confiance
  secteurs_verif$NB_SORTIE <- nb_sortie
  secteurs_verif$NB_STABLE <- nb_stable
  secteurs_verif$NB_AVERIF <- nb_averif
  secteurs_verif$NB_INSTABLE <- nb_instable
  secteurs_verif$ERR_VOL_MAX <- err_vol_max_sect
  secteurs_verif$Q_SORTIE_MAX <- q_sortie_max_sect
  secteurs_verif$SCENARIOS_INSTABLES <- scenarios_instables_txt
  secteurs_verif$DIAGNOSTIC <- diagnostic_txt

  sf::st_write(secteurs_verif, dsn = gpkg_verif, layer = "secteurs_stabilite",
               delete_layer = TRUE, quiet = TRUE)

  if (length(liste_details) > 0) {
    df_tous <- do.call(rbind, liste_details)
    rownames(df_tous) <- NULL
    sf::st_write(df_tous, dsn = gpkg_verif, layer = "scenarios_details",
                 append = TRUE, delete_layer = TRUE, quiet = TRUE)

    df_ko <- df_tous[df_tous$STATUT != "STABLE", , drop = FALSE]
    if (nrow(df_ko) > 0) {
      # Joindre la geometrie du secteur pour visualisation directe dans QGIS
      geom_idx <- match(df_ko$NOM, secteurs_orig$NOM)
      sf_ko <- sf::st_sf(df_ko, geometry = sf::st_geometry(secteurs_orig)[geom_idx])
      sf::st_write(sf_ko, dsn = gpkg_verif, layer = "scenarios_instables",
                   append = TRUE, delete_layer = TRUE, quiet = TRUE)
    }
  }

  # 2. Creation du fichier secteurs de reprise (<nom>_reprise.gpkg + .qml)
  gpkg_reprise <- file.path(dsnlayer, paste0(base_nom, "_reprise.gpkg"))
  secteurs_reprise <- secteurs_orig

  idx_reprise <- if (inclure_a_verifier) {
    which(stab_statut %in% c("INSTABLE", "A_VERIFIER"))
  } else {
    which(stab_statut == "INSTABLE")
  }

  if ("STEP_PRE" %in% names(secteurs_reprise) && length(idx_reprise) > 0) {
    secteurs_reprise$STEP_PRE[idx_reprise] <- 0
  }

  if (file.exists(gpkg_reprise)) unlink(gpkg_reprise)
  sf::st_write(secteurs_reprise, dsn = gpkg_reprise, delete_layer = TRUE, quiet = TRUE)

  # Copie du fichier .qml associe si present
  qml_orig <- file.path(dsnlayer, paste0(base_nom, ".qml"))
  qml_reprise <- file.path(dsnlayer, paste0(base_nom, "_reprise.qml"))
  if (file.exists(qml_orig)) {
    file.copy(qml_orig, qml_reprise, overwrite = TRUE)
    cat("QML copie vers :", qml_reprise, "\n")
  } else {
    cat("Aucun fichier QML trouve a copier (", qml_orig, ")\n")
  }

  # 3. Resume console
  cat("\n--- RESUME VERIFICATION STABILITE ---\n")
  cat(sprintf("  Secteurs STABLE      : %d\n", sum(stab_statut == "STABLE")))
  cat(sprintf("  Secteurs A_VERIFIER  : %d\n", sum(stab_statut == "A_VERIFIER")))
  cat(sprintf("  Secteurs INSTABLE    : %d (STEP_PRE mis a 0 dans reprise)\n", sum(stab_statut == "INSTABLE")))
  cat(sprintf("  Secteurs NON_CALCULE : %d\n", sum(stab_statut == "NON_CALCULE")))
  cat("  GPKG diagnostic      :", gpkg_verif, "\n")
  cat("  GPKG reprise         :", gpkg_reprise, "\n")
  cat("========================================================================\n\n")

  invisible(list(
    gpkg_verif = gpkg_verif,
    gpkg_reprise = gpkg_reprise,
    secteurs = secteurs_verif
  ))
}
