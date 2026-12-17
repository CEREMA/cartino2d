# ==============================================================================
# Cartino2D - Utilitaires partages pour Vidéo (Etape 17) & Dashboard HTML (Etape 18)
# ==============================================================================

c2d_vh_detect_script_dir <- function() {
  cmd_args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", cmd_args, value = TRUE)
  if (length(file_arg) > 0L) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1L]), winslash = "/", mustWork = FALSE)))
  }
  for (i in rev(seq_len(sys.nframe()))) {
    f_env <- sys.frame(i)
    if (!is.null(f_env$ofile) && nzchar(f_env$ofile)) {
      return(dirname(normalizePath(f_env$ofile, winslash = "/", mustWork = FALSE)))
    }
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && isTRUE(tryCatch(rstudioapi::isAvailable(), error = function(e) FALSE))) {
    doc_path <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(doc_path) && file.exists(doc_path)) {
      return(dirname(normalizePath(doc_path, winslash = "/", mustWork = FALSE)))
    }
  }
  if (exists("chem_routine", inherits = TRUE)) {
    cand <- file.path(get("chem_routine", inherits = TRUE), "C2D")
    if (dir.exists(cand)) return(normalizePath(cand, winslash = "/", mustWork = FALSE))
  }
  if (dir.exists("C2D")) return(normalizePath("C2D", winslash = "/", mustWork = FALSE))
  normalizePath(".", winslash = "/", mustWork = FALSE)
}

.c2d_vh_script_dir <- c2d_vh_detect_script_dir()

c2d_vh_get_c2d_dir <- function(chem_routine = NULL) {
  if (!is.null(chem_routine) && nzchar(chem_routine)) {
    cand <- file.path(chem_routine, "C2D")
    if (dir.exists(cand)) return(normalizePath(cand, winslash = "/", mustWork = FALSE))
  }
  if (exists("chem_routine", envir = .GlobalEnv, inherits = FALSE)) {
    cr <- get("chem_routine", envir = .GlobalEnv, inherits = FALSE)
    if (!is.null(cr) && nzchar(cr)) {
      cand <- file.path(cr, "C2D")
      if (dir.exists(cand)) return(normalizePath(cand, winslash = "/", mustWork = FALSE))
    }
  }
  if (exists(".c2d_vh_script_dir", inherits = TRUE) &&
      file.exists(file.path(.c2d_vh_script_dir, "Cartino2D_VideoHTML_Utils.R"))) {
    return(.c2d_vh_script_dir)
  }
  c2d_vh_detect_script_dir()
}

c2d_vh_get_doss_qml <- function() {
  if (exists("Doss_Qml", envir = .GlobalEnv, inherits = FALSE)) {
    dq <- get("Doss_Qml", envir = .GlobalEnv, inherits = FALSE)
    if (!is.null(dq) && nzchar(dq)) return(as.character(dq)[1L])
  }
  "_Cartino2D_Qml_et_autre"
}

c2d_vh_resolve_resource_path <- function(p, c2d_dir) {
  if (is.null(p) || !nzchar(p)) return(NULL)
  if (file.exists(p)) return(normalizePath(p, winslash = "/"))
  rel_c2d <- file.path(c2d_dir, sub("^C2D/", "", p))
  if (file.exists(rel_c2d)) return(normalizePath(rel_c2d, winslash = "/"))
  rel_root <- file.path(dirname(c2d_dir), p)
  if (file.exists(rel_root)) return(normalizePath(rel_root, winslash = "/"))
  p
}

c2d_vh_default_logo <- function(c2d_dir, doss_qml = NULL) {
  if (is.null(doss_qml) || !nzchar(doss_qml)) doss_qml <- c2d_vh_get_doss_qml()
  cand <- file.path(c2d_dir, doss_qml, "VIDEOS", "Logo RF Cerema horizontal.jpg")
  if (file.exists(cand)) return(normalizePath(cand, winslash = "/"))
  NULL
}

c2d_vh_default_templates <- function(c2d_dir, doss_qml = NULL, include_qpt = FALSE) {
  if (is.null(doss_qml) || !nzchar(doss_qml)) doss_qml <- c2d_vh_get_doss_qml()
  qml_dir <- file.path(c2d_dir, doss_qml)
  hsf <- list(
    dataset = "SCALAR FLOWRATE",
    qml     = normalizePath(file.path(qml_dir, "HSF_m2_s.qml"), winslash = "/", mustWork = FALSE)
  )
  hwh <- list(
    dataset = "WATER DEPTH",
    qml     = normalizePath(file.path(qml_dir, "HWH_m.qml"), winslash = "/", mustWork = FALSE)
  )
  if (isTRUE(include_qpt)) {
    hsf$qpt <- normalizePath(file.path(qml_dir, "VIDEOS", "Spatial_HSF.qpt"), winslash = "/", mustWork = FALSE)
    hwh$qpt <- normalizePath(file.path(qml_dir, "VIDEOS", "Spatial_HWH.qpt"), winslash = "/", mustWork = FALSE)
  }
  list(HSF = hsf, HWH = hwh)
}

c2d_vh_default_params <- function() {
  list(
    VH_titre_evt          = NULL,
    VH_t0_override        = NULL,
    VH_ouv_hydrau_buf_m   = 15,
    VH_show_runoff_inset  = TRUE,
    VH_runoff_var         = "ACC RUNOFF",
    VH_pluie_file         = NULL,
    VH_valid_zone_file    = NULL,
    VH_ouv_hydrau_file    = NULL,
    VH_bottom_clean_file  = NULL,
    VH_mnt_nat_file       = NULL,
    VH_mnt_final_file     = NULL,
    VH_couches_temporelles = list(),
    VH_do_alter_video     = TRUE,
    VH_alter_vars_video   = c("WATER DEPTH", "SCALAR FLOWRATE", "FREE SURFACE", "BOTTOM", "ACC RUNOFF"),
    VH_do_alter_html      = TRUE,
    VH_alter_vars_html    = c("WATER DEPTH", "SCALAR FLOWRATE", "FREE SURFACE", "BOTTOM", "ACC RUNOFF"),
    VH_moteur_rendu       = "python",
    VH_format_video       = "ppt_16_9",
    VH_fusion_mode        = "hstack",
    VH_fps                = 5L,
    VH_dpi                = 150L,
    VH_basemap_source     = "auto",
    VH_fond_carte_file    = NULL,
    VH_basemap_blur       = 2L,
    VH_basemap_alpha      = 0.55,
    VH_hillshade_z_factor = 3.5,
    VH_sous_dossier_video = "Videos",
    VH_mode_rendu_html    = "webgl",
    VH_standalone_html    = TRUE,
    VH_fps_defaut_html    = 5L,
    VH_sous_dossier_html  = "Dashboards_HTML",
    VH_radar_ext_path       = NULL,
    VH_radar_buffer_km      = 50,
    VH_radar_palette        = "intensite_mmh",
    VH_pluvios_sources      = list(),
    VH_auto_download_mf_6min = TRUE,
    VH_meteo_cache_dir      = NULL,
    VH_infoclimat_api_key   = NULL,
    VH_max_frames           = NULL,
    VH_n_workers          = NULL,
    VH_logo_file          = NULL,
    VH_logos_extra        = character(0),
    VH_templates          = NULL,
    VH_python_exe         = NULL,
    VH_qgis_dir           = NULL,
    VH_ffmpeg_exe         = NULL,
    VH_run_telfile_cmd    = NULL,
    VH_telemac_env_bat    = NULL
  )
}

c2d_vh_load_params <- function(chem_routine = NULL, param_file = NULL) {
  defaults <- c2d_vh_default_params()
  c2d_dir  <- c2d_vh_get_c2d_dir(chem_routine)
  param_dir <- file.path(dirname(c2d_dir), "C2D_ParamUser")

  chosen_file <- param_file
  if (is.null(chosen_file) && dir.exists(param_dir)) {
    all_files <- list.files(param_dir, pattern = "^C2D_ParamVideoHTML.*\\.R$", full.names = TRUE)
    tpl_file  <- file.path(param_dir, "C2D_ParamVideoHTML_TEMPLATE.R")
    non_tpl   <- all_files[!grepl("_TEMPLATE\\.R$", basename(all_files), ignore.case = TRUE)]

    if (length(non_tpl) == 0L && file.exists(tpl_file)) {
      target_default <- file.path(param_dir, "C2D_ParamVideoHTML.R")
      file.copy(tpl_file, target_default, overwrite = FALSE)
      if (file.exists(target_default)) {
        non_tpl <- target_default
      } else {
        non_tpl <- tpl_file
      }
    }

    if (length(non_tpl) == 1L) {
      chosen_file <- non_tpl[1L]
    } else if (length(non_tpl) > 1L) {
      bns <- basename(non_tpl)
      sel <- utils::select.list(
        bns,
        preselect = bns[1L],
        title     = "Choix du fichier de parametres Video / HTML",
        multiple  = FALSE,
        graphics  = TRUE
      )
      if (!nzchar(sel)) stop("Aucun fichier C2D_ParamVideoHTML selectionne.")
      chosen_file <- non_tpl[match(sel, bns)]
    }
  }

  if (!is.null(chosen_file)) {
    if (!file.exists(chosen_file)) {
      stop("Fichier de parametres Video/HTML introuvable : ", chosen_file)
    }
    message("[Cartino2D Video/HTML] Chargement parametres : ", chosen_file)
    env <- new.env(parent = baseenv())
    sys.source(chosen_file, envir = env)
    for (nm in names(defaults)) {
      if (exists(nm, envir = env, inherits = FALSE)) {
        defaults[[nm]] <- get(nm, envir = env, inherits = FALSE)
      }
    }
  }
  defaults
}

c2d_vh_read_serafin_meta <- function(res_path) {
  if (is.null(res_path) || !nzchar(res_path) || !file.exists(res_path)) return(NULL)
  tryCatch({
    fsize_bytes <- as.numeric(file.info(res_path)$size)
    if (is.na(fsize_bytes) || fsize_bytes < 128) return(NULL)
    con <- file(res_path, "rb")
    on.exit(close(con), add = TRUE)

    tlen <- readBin(con, "integer", n = 1L, size = 4L, endian = "big")
    if (length(tlen) == 0L || is.na(tlen) || tlen <= 0L || tlen > 1024L) return(NULL)
    seek(con, where = as.numeric(tlen) + 4, origin = "current")

    nbv_len <- readBin(con, "integer", n = 1L, size = 4L, endian = "big")
    nbv_vals <- readBin(con, "integer", n = 2L, size = 4L, endian = "big")
    seek(con, where = 4, origin = "current")
    nbv <- sum(nbv_vals)
    if (is.na(nbv) || nbv <= 0L || nbv > 500L) return(NULL)

    var_names <- character(nbv)
    for (iv in seq_len(nbv)) {
      vlen <- readBin(con, "integer", n = 1L, size = 4L, endian = "big")
      if (length(vlen) == 0L || is.na(vlen) || vlen <= 0L) return(NULL)
      vraw <- readBin(con, "raw", n = vlen)
      seek(con, where = 4, origin = "current")
      n_keep <- min(16L, length(vraw))
      vraw_16 <- vraw[seq_len(n_keep)]
      vraw_16[vraw_16 == as.raw(0L)] <- charToRaw(" ")
      var_names[iv] <- trimws(rawToChar(vraw_16))
    }

    plen <- readBin(con, "integer", n = 1L, size = 4L, endian = "big")
    iparam <- readBin(con, "integer", n = 10L, size = 4L, endian = "big")
    seek(con, where = 4, origin = "current")
    if (length(iparam) >= 10L && identical(iparam[10L], 1L)) {
      dlen <- readBin(con, "integer", n = 1L, size = 4L, endian = "big")
      seek(con, where = as.numeric(dlen) + 4, origin = "current")
    }

    mlen <- readBin(con, "integer", n = 1L, size = 4L, endian = "big")
    mvals <- readBin(con, "integer", n = 4L, size = 4L, endian = "big")
    seek(con, where = 4, origin = "current")
    nelem <- as.numeric(mvals[1L])
    npoin <- as.numeric(mvals[2L])
    ndp   <- as.numeric(mvals[3L])
    if (is.na(npoin) || npoin <= 0 || is.na(nelem) || nelem <= 0) return(NULL)

    rec_ikle <- readBin(con, "integer", n = 1L, size = 4L, endian = "big")
    seek(con, where = as.numeric(rec_ikle) + 4, origin = "current")
    rec_ipobo <- readBin(con, "integer", n = 1L, size = 4L, endian = "big")
    seek(con, where = as.numeric(rec_ipobo) + 4, origin = "current")

    rec_x <- as.numeric(readBin(con, "integer", n = 1L, size = 4L, endian = "big"))
    if (rec_x < 0) rec_x <- rec_x + 4294967296
    fsize <- as.integer(round(rec_x / npoin))
    if (!(fsize %in% c(4L, 8L))) return(NULL)
    seek(con, where = rec_x + 4, origin = "current")

    rec_y <- as.numeric(readBin(con, "integer", n = 1L, size = 4L, endian = "big"))
    if (rec_y < 0) rec_y <- rec_y + 4294967296
    seek(con, where = rec_y + 4, origin = "current")

    data_start <- seek(con)
    frame_bytes <- (fsize + 8) + as.numeric(nbv) * (as.numeric(fsize) * npoin + 8)
    n_frames <- as.integer(floor((fsize_bytes - data_start) / frame_bytes))
    list(n_frames = n_frames, var_names = var_names, npoin = npoin, nelem = nelem, fsize = fsize)
  }, error = function(e) NULL)
}

c2d_vh_select_res_scenarios <- function(dsnlayerC, titre_prefix = "Video / HTML", min_frames = 3L) {
  if (!dir.exists(dsnlayerC)) {
    cat("[Cartino2D Video/HTML] Dossier secteur introuvable :", dsnlayerC, "\n")
    return(character(0))
  }
  res_files <- list.files(dsnlayerC, pattern = "\\.res$", full.names = TRUE, ignore.case = TRUE)
  res_files <- res_files[!grepl("_light\\.res$", basename(res_files), ignore.case = TRUE)]
  if (length(res_files) == 0L) {
    cat("[Cartino2D Video/HTML] Aucun fichier .res trouve dans :", dsnlayerC, "\n")
    return(character(0))
  }
  ord <- order(basename(res_files))
  res_files <- res_files[ord]

  metas <- lapply(res_files, c2d_vh_read_serafin_meta)
  n_frames_vec <- vapply(metas, function(m) if (is.null(m)) 0L else as.integer(m$n_frames), integer(1L))
  keep <- n_frames_vec >= as.integer(min_frames)
  n_skip <- sum(!keep)
  if (n_skip > 0L) {
    cat("[Cartino2D Video/HTML]", n_skip, "fichier(s) .res ignore(s) (<= 2 pas de temps).\n")
  }
  res_files <- res_files[keep]
  n_frames_vec <- n_frames_vec[keep]
  if (length(res_files) == 0L) {
    cat("[Cartino2D Video/HTML] Aucun fichier .res avec plus de 2 pas de temps dans :", dsnlayerC, "\n")
    return(character(0))
  }

  labels <- sprintf("%s (%d pas)", basename(res_files), n_frames_vec)
  sel <- utils::select.list(
    labels,
    preselect = labels[1L],
    title     = paste0("[", basename(dsnlayerC), "] Choisir le(s) scenario(s) (.res) - ", titre_prefix),
    multiple  = TRUE,
    graphics  = TRUE
  )
  if (length(sel) == 0L) return(character(0))
  normalizePath(res_files[match(sel, labels)], winslash = "/")
}

c2d_vh_build_title <- function(params, contour = NULL, res_file = NULL) {
  sect_nom <- if (!is.null(contour) && "NOM" %in% names(contour)) as.character(contour$NOM[1L]) else ""
  zone_nom <- if (!is.null(contour) && "NOMPOST" %in% names(contour)) as.character(contour$NOMPOST[1L]) else ""
  scen_nom <- if (!is.null(res_file) && nzchar(res_file)) tools::file_path_sans_ext(basename(res_file)) else ""
  if (!nzchar(sect_nom) && !is.null(res_file)) sect_nom <- basename(dirname(res_file))
  if (!nzchar(zone_nom) && !is.null(res_file)) zone_nom <- basename(dirname(dirname(res_file)))

  raw_title <- params$VH_titre_evt
  if (!is.null(raw_title) && nzchar(trimws(as.character(raw_title)))) {
    txt <- as.character(raw_title)[1L]
    txt <- gsub("\\{SECTEUR\\}", sect_nom, txt)
    txt <- gsub("\\{NOMPOST\\}", zone_nom, txt)
    txt <- gsub("\\{SCENARIO\\}", scen_nom, txt)
    return(txt)
  }

  lignes <- character(0)
  if (nzchar(scen_nom)) lignes <- c(lignes, paste0("Evenement: ", scen_nom))
  if (nzchar(sect_nom)) lignes <- c(lignes, paste0("Secteur: ", sect_nom))
  if (nzchar(zone_nom)) lignes <- c(lignes, paste0("Zone: ", zone_nom))
  if (length(lignes) == 0L) return("Cartino2D")
  paste(lignes, collapse = "\n")
}

c2d_vh_unquote <- function(x) {
  if (is.null(x) || !nzchar(x)) return("")
  gsub('^"|"$', "", trimws(as.character(x)[1L]))
}

c2d_vh_is_valid_python <- function(p) {
  if (is.null(p) || !nzchar(p)) return(FALSE)
  !grepl("WindowsApps", p, ignore.case = TRUE) && file.exists(p)
}

c2d_vh_detect_python <- function(user_python = NULL) {
  if (!is.null(user_python) && nzchar(user_python)) {
    p <- c2d_vh_unquote(user_python)
    if (c2d_vh_is_valid_python(p)) return(normalizePath(p, winslash = "/"))
  }
  if (exists("Bug_python", envir = .GlobalEnv, inherits = FALSE)) {
    bp <- c2d_vh_unquote(get("Bug_python", envir = .GlobalEnv, inherits = FALSE))
    if (nzchar(bp)) {
      resolved <- if (file.exists(bp)) bp else Sys.which(bp)
      if (c2d_vh_is_valid_python(resolved)) return(normalizePath(resolved, winslash = "/"))
    }
  }
  if (exists("telemac_folder", envir = .GlobalEnv, inherits = FALSE)) {
    tf <- c2d_vh_unquote(get("telemac_folder", envir = .GlobalEnv, inherits = FALSE))
    if (nzchar(tf) && dir.exists(tf)) {
      py_globs <- c(
        Sys.glob(file.path(tf, "external", "python*", "python.exe")),
        Sys.glob(file.path(tf, "python*", "python.exe"))
      )
      py_globs <- py_globs[file.exists(py_globs)]
      if (length(py_globs) > 0L) return(normalizePath(py_globs[1L], winslash = "/"))
    }
  }
  for (cand in c("python", "python3")) {
    found <- Sys.which(cand)
    if (c2d_vh_is_valid_python(found)) return(normalizePath(found, winslash = "/"))
  }
  stop("Python introuvable. Renseignez 'VH_python_exe' dans C2D_ParamVideoHTML.R.")
}

c2d_vh_can_use_telemac_bat <- function(user_python = NULL) {
  (is.null(user_python) || !nzchar(c2d_vh_unquote(user_python))) &&
    exists("run_telemac_py_bat", mode = "function") &&
    exists("telemac_folder", envir = .GlobalEnv, inherits = FALSE) &&
    nzchar(c2d_vh_unquote(get("telemac_folder", envir = .GlobalEnv, inherits = FALSE)))
}

c2d_vh_run_python_script <- function(py_script, args_vec, out_dir_path, user_python = NULL, env_bat = NULL, label = "Script Python", tag = "Cartino2D Video/HTML") {
  if (!file.exists(py_script)) stop("Script Python introuvable : ", py_script)
  py_script_n <- normalizePath(py_script, winslash = "/")
  args_str <- paste(sprintf('"%s"', args_vec), collapse = " ")

  if (c2d_vh_can_use_telemac_bat(user_python)) {
    bat_name <- paste0("run_vh_", gsub("[^a-zA-Z0-9]+", "_", tolower(label)), ".bat")
    bat_path <- file.path(out_dir_path, bat_name)
    py_cmd <- sprintf('python "%s" %s', py_script_n, args_str)
    message("[", tag, "] ", label, " (TELEMAC Python) : ", py_cmd)
    status <- run_telemac_py_bat(bat_path, py_cmd)
    if (!identical(as.integer(status), 0L)) {
      stop("Echec (", label, "), code retour = ", status)
    }
    return(invisible(TRUE))
  }

  py_bin <- c2d_vh_detect_python(user_python)
  if (!is.null(env_bat) && nzchar(env_bat)) {
    env_bat_n <- normalizePath(env_bat, winslash = "/", mustWork = TRUE)
    cmd <- sprintf('cmd /c "call "%s" && "%s" "%s" %s"', env_bat_n, py_bin, py_script_n, args_str)
  } else {
    cmd <- sprintf('"%s" "%s" %s', py_bin, py_script_n, args_str)
  }
  c2d_vh_run_system_checked(cmd, label, tag = tag)
  invisible(TRUE)
}

c2d_vh_detect_telemac_env <- function(user_env_bat = NULL) {
  if (!is.null(user_env_bat) && nzchar(user_env_bat)) {
    p <- c2d_vh_unquote(user_env_bat)
    if (!file.exists(p)) stop("telemac_env_bat introuvable : ", p)
    return(normalizePath(p, winslash = "/"))
  }
  tel_roots <- character(0)
  if (exists("telemac_folder", envir = .GlobalEnv, inherits = FALSE)) {
    tf <- c2d_vh_unquote(get("telemac_folder", envir = .GlobalEnv, inherits = FALSE))
    if (nzchar(tf)) tel_roots <- c(tel_roots, tf)
  }
  tel_roots <- unique(c(tel_roots, Sys.glob("C:/TELEMAC/*"), Sys.glob("C:/openTELEMAC/*")))
  for (r in tel_roots) {
    if (!dir.exists(r)) next
    bats <- Sys.glob(file.path(r, "configs", "pysource*.bat"))
    bats <- bats[file.exists(bats)]
    if (length(bats) > 0L) return(normalizePath(bats[1L], winslash = "/"))
  }
  NULL
}

c2d_vh_detect_run_telfile <- function(user_cmd = NULL) {
  if (!is.null(user_cmd) && nzchar(user_cmd)) return(user_cmd)
  if (exists("telemac_folder", envir = .GlobalEnv, inherits = FALSE)) {
    tf <- c2d_vh_unquote(get("telemac_folder", envir = .GlobalEnv, inherits = FALSE))
    cand <- file.path(tf, "scripts", "python3", "run_telfile.py")
    if (file.exists(cand)) return(normalizePath(cand, winslash = "/"))
  }
  from_path <- Sys.which("run_telfile.py")
  if (nzchar(from_path)) return(normalizePath(from_path, winslash = "/"))
  for (r in c(Sys.glob("C:/TELEMAC/*"), Sys.glob("C:/openTELEMAC/*"))) {
    cand <- file.path(r, "scripts", "python3", "run_telfile.py")
    if (file.exists(cand)) return(normalizePath(cand, winslash = "/"))
  }
  "run_telfile.py"
}

c2d_vh_detect_qgis_runner <- function(user_qgis_dir = NULL) {
  candidates <- character(0)
  if (!is.null(user_qgis_dir) && nzchar(user_qgis_dir)) {
    candidates <- c2d_vh_unquote(user_qgis_dir)
  } else {
    if (exists("OSGeo4W_path", envir = .GlobalEnv, inherits = FALSE)) {
      o4w <- c2d_vh_unquote(get("OSGeo4W_path", envir = .GlobalEnv, inherits = FALSE))
      if (nzchar(o4w)) candidates <- c(candidates, dirname(o4w))
    }
    pf_qgis <- Sys.glob("C:/Program Files/QGIS*")
    if (length(pf_qgis) > 0L) candidates <- c(candidates, sort(pf_qgis, decreasing = TRUE))
    candidates <- unique(c(candidates, "C:/OSGeo4W", "C:/OSGeo4W64", "C:/QGIS"))
  }

  for (root in candidates) {
    if (!dir.exists(root)) next
    bat_qgis <- Sys.glob(file.path(root, "bin", "python-qgis*.bat"))
    if (length(bat_qgis) > 0L) {
      return(list(type = "bat", bin = normalizePath(bat_qgis[1L], winslash = "/"), root = root))
    }
    o4w_env <- file.path(root, "bin", "o4w_env.bat")
    py3     <- file.path(root, "bin", "python3.exe")
    if (file.exists(o4w_env) && file.exists(py3)) {
      return(list(
        type = "o4w",
        env  = normalizePath(o4w_env, winslash = "/"),
        bin  = normalizePath(py3, winslash = "/"),
        root = root
      ))
    }
  }
  stop("Installation QGIS introuvable. Renseignez 'VH_qgis_dir' dans C2D_ParamVideoHTML.R.")
}

c2d_vh_detect_ffmpeg <- function(user_ffmpeg = NULL) {
  if (!is.null(user_ffmpeg) && nzchar(user_ffmpeg)) {
    p <- c2d_vh_unquote(user_ffmpeg)
    if (file.exists(p)) return(normalizePath(p, winslash = "/"))
  }
  from_path <- Sys.which("ffmpeg")
  if (nzchar(from_path)) return(normalizePath(from_path, winslash = "/"))
  known <- c(
    "C:/Program Files/Shotcut/ffmpeg.exe",
    "C:/OSGeo4W/bin/ffmpeg.exe",
    "C:/ffmpeg/bin/ffmpeg.exe"
  )
  for (p in known) {
    if (file.exists(p)) return(normalizePath(p, winslash = "/"))
  }
  stop("ffmpeg.exe introuvable. Renseignez 'VH_ffmpeg_exe' dans C2D_ParamVideoHTML.R.")
}

c2d_vh_run_system_checked <- function(cmd, label, tag = "Cartino2D Video/HTML") {
  message("[", tag, "] ", label, " : ", cmd)
  status <- system(cmd)
  if (!identical(status, 0L)) {
    stop("Echec (", label, "), code retour = ", status)
  }
}

c2d_vh_resolve_alter_vars <- function(res_in, vars) {
  meta <- c2d_vh_read_serafin_meta(res_in)
  if (is.null(meta) || length(meta$var_names) == 0L) return(vars)

  norm_fn <- function(s) trimws(gsub("[^a-z0-9]+", " ", tolower(as.character(s))))
  avail_raw <- meta$var_names
  avail_norm <- vapply(avail_raw, norm_fn, character(1L))

  synonyms <- list(
    c("WATER DEPTH", "HAUTEUR D EAU", "HAUTEUR EAU"),
    c("SCALAR FLOWRATE", "DEBIT SCALAIRE", "DEBIT LINEIQUE", "MAX SCA FLOWRAT"),
    c("FREE SURFACE", "SURFACE LIBRE", "COTE SURFACE LIBRE"),
    c("BOTTOM", "FOND", "COTE DU FOND"),
    c("ACC RUNOFF", "ACC. RUNOFF", "CUMULATED RUNOFF", "RUISSELLEMENT", "PLUIE NETTE", "NET RAINFALL")
  )

  matched <- character(0)
  for (v in vars) {
    vn <- norm_fn(v)
    cands <- vn
    for (grp in synonyms) {
      grp_n <- vapply(grp, norm_fn, character(1L))
      if (vn %in% grp_n) {
        cands <- unique(c(cands, grp_n))
        break
      }
    }
    hit <- character(0)
    for (cn in cands) {
      idx <- which(avail_norm == cn)
      if (length(idx) == 0L) idx <- which(grepl(cn, avail_norm, fixed = TRUE))
      if (length(idx) > 0L) {
        hit <- avail_raw[idx[1L]]
        break
      }
    }
    if (length(hit) > 0L && nzchar(hit)) {
      matched <- c(matched, hit)
    }
  }
  matched <- unique(matched)
  if (length(matched) == 0L) return(vars)
  matched
}

c2d_vh_run_alter <- function(res_in, out_dir_path, vars, telfile_cmd, env_bat = NULL, py_bin = NULL, user_python = NULL, tag = "Cartino2D Video/HTML") {
  res_light <- file.path(out_dir_path, paste0(tools::file_path_sans_ext(basename(res_in)), "_light.res"))
  resolved_vars <- c2d_vh_resolve_alter_vars(res_in, vars)
  vars_arg  <- paste(resolved_vars, collapse = ",")
  res_in_n  <- normalizePath(res_in, winslash = "/", mustWork = TRUE)
  res_out_n <- normalizePath(res_light, winslash = "/", mustWork = FALSE)

  is_py <- grepl("\\.py$", telfile_cmd, ignore.case = TRUE)
  if (is_py && c2d_vh_can_use_telemac_bat(user_python)) {
    bat_path <- file.path(out_dir_path, "run_vh_alter.bat")
    py_cmd <- sprintf('python "%s" alter "%s" "%s" --vars "%s"', telfile_cmd, res_in_n, res_out_n, vars_arg)
    message("[", tag, "] Allegement .res (alter, TELEMAC Python) : ", py_cmd)
    status <- run_telemac_py_bat(bat_path, py_cmd)
    if (!identical(as.integer(status), 0L)) {
      stop("Echec (Allegement .res (alter)), code retour = ", status)
    }
  } else {
    if (!is.null(env_bat) && nzchar(env_bat)) {
      env_bat_n <- normalizePath(env_bat, winslash = "/", mustWork = TRUE)
      telfile_call <- if (is_py && !is.null(py_bin)) {
        sprintf('"%s" "%s"', py_bin, telfile_cmd)
      } else if (is_py) {
        sprintf('python "%s"', telfile_cmd)
      } else {
        sprintf('"%s"', telfile_cmd)
      }
      cmd <- sprintf(
        'cmd /c "call "%s" && %s alter "%s" "%s" --vars "%s""',
        env_bat_n, telfile_call, res_in_n, res_out_n, vars_arg
      )
    } else {
      telfile_call <- if (is_py) {
        py_exec <- if (!is.null(py_bin)) py_bin else c2d_vh_detect_python(user_python)
        sprintf('"%s" "%s"', py_exec, telfile_cmd)
      } else {
        shQuote(telfile_cmd)
      }
      cmd <- sprintf('%s alter "%s" "%s" --vars "%s"', telfile_call, res_in_n, res_out_n, vars_arg)
    }
    c2d_vh_run_system_checked(cmd, "Allegement .res (alter)", tag = tag)
  }

  if (!file.exists(res_light)) {
    stop("Le fichier allege n'a pas ete cree : ", res_light)
  }
  res_light
}

c2d_vh_detect_nearby_vector <- function(user_file = NULL, res_path = NULL, candidates = character(0), label = "fichier", extra_dirs = character(0)) {
  if (!is.null(user_file) && nzchar(user_file)) {
    if (!file.exists(user_file)) stop(label, " introuvable : ", user_file)
    return(normalizePath(user_file, winslash = "/"))
  }
  search_dirs <- character(0)
  if (!is.null(res_path)) {
    res_dir <- dirname(res_path)
    search_dirs <- c(res_dir, dirname(res_dir))
  }
  if (length(extra_dirs) > 0L) search_dirs <- c(search_dirs, extra_dirs)
  search_dirs <- unique(search_dirs[nzchar(search_dirs) & dir.exists(search_dirs)])
  for (d in search_dirs) {
    for (fname in candidates) {
      cand <- file.path(d, fname)
      if (file.exists(cand)) return(normalizePath(cand, winslash = "/"))
    }
  }
  NULL
}

c2d_vh_detect_nearby_pattern <- function(user_file = NULL, res_path = NULL, patterns = character(0), label = "fichier", extra_dirs = character(0)) {
  if (!is.null(user_file) && nzchar(user_file)) {
    if (!file.exists(user_file)) stop(label, " introuvable : ", user_file)
    return(normalizePath(user_file, winslash = "/"))
  }
  search_dirs <- character(0)
  if (!is.null(res_path)) {
    res_dir <- dirname(res_path)
    sub_dirs <- list.dirs(res_dir, recursive = FALSE, full.names = TRUE)
    search_dirs <- c(res_dir, sub_dirs, dirname(res_dir))
  }
  if (length(extra_dirs) > 0L) search_dirs <- c(search_dirs, extra_dirs)
  search_dirs <- unique(search_dirs[nzchar(search_dirs) & dir.exists(search_dirs)])
  for (pat in patterns) {
    for (d in search_dirs) {
      hits <- list.files(d, pattern = pat, full.names = TRUE, ignore.case = TRUE)
      if (length(hits) > 0L) return(normalizePath(hits[1L], winslash = "/"))
    }
  }
  NULL
}
