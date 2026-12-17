# ==============================================================================
# Cartino2D - Etape 18 : Export & Dashboard HTML interactif (Leaflet)
# ==============================================================================
# Integre au pilotage Cartino2D (Etape 15 du menu C2D_RUN.R) et utilisable en
# mode autonome via executer_etape_dashboard().
# Les parametres utilisateur se trouvent dans C2D_ParamUser/C2D_ParamVideoHTML*.R
# ==============================================================================

.c2d_dash_detect_dir <- function() {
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
  if (exists("chem_routine", envir = .GlobalEnv, inherits = FALSE)) {
    cand <- file.path(get("chem_routine", envir = .GlobalEnv, inherits = FALSE), "C2D")
    if (dir.exists(cand)) return(normalizePath(cand, winslash = "/", mustWork = FALSE))
  }
  if (file.exists("C2D/Cartino2D_Etape18_Dashboard_python.py")) {
    return(normalizePath("C2D", winslash = "/", mustWork = FALSE))
  }
  normalizePath(".", winslash = "/", mustWork = FALSE)
}

.c2d_dash_script_dir <- .c2d_dash_detect_dir()

.c2d_dash_ensure_utils <- function() {
  if (exists("c2d_vh_load_params", mode = "function")) return(invisible(TRUE))
  c2d_dir <- if (exists("chem_routine", envir = .GlobalEnv, inherits = FALSE)) {
    file.path(get("chem_routine", envir = .GlobalEnv, inherits = FALSE), "C2D")
  } else {
    .c2d_dash_script_dir
  }
  utils_path <- file.path(c2d_dir, "Cartino2D_VideoHTML_Utils.R")
  if (!file.exists(utils_path)) {
    stop("Fichier utilitaire introuvable : ", utils_path)
  }
  source(utils_path, encoding = "utf-8")
  invisible(TRUE)
}

c2d_dash_write_config <- function(cfg_list, out_dir_path) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Le package R 'jsonlite' est requis (install.packages('jsonlite')).")
  }
  cfg_path <- file.path(out_dir_path, "config_dashboard.json")
  jsonlite::write_json(cfg_list, path = cfg_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
  normalizePath(cfg_path, winslash = "/")
}

c2d_dash_run_python <- function(py_bin, py_script, cfg_path) {
  if (!file.exists(py_script)) stop("Script Python dashboard introuvable : ", py_script)
  cmd <- sprintf('"%s" "%s" "%s"', py_bin, py_script, cfg_path)
  c2d_vh_run_system_checked(cmd, "Generation overlays & dashboard HTML", tag = "Cartino2D Dashboard")
}

Etape18_Dashboard <- function(res_file, dsnlayerC = dirname(res_file), contour = NULL, params = NULL, out_dir = NULL) {
  .c2d_dash_ensure_utils()
  if (is.null(res_file) || !nzchar(res_file) || !file.exists(res_file)) {
    stop("Fichier .res introuvable : ", res_file)
  }

  c2d_dir <- c2d_vh_get_c2d_dir()
  if (is.null(params)) {
    params <- c2d_vh_load_params()
  }

  sous_doss <- if (!is.null(params$VH_sous_dossier_html) && nzchar(params$VH_sous_dossier_html)) {
    params$VH_sous_dossier_html
  } else {
    "Dashboards_HTML"
  }
  if (is.null(out_dir) || !nzchar(out_dir)) {
    out_dir <- file.path(dsnlayerC, sous_doss, tools::file_path_sans_ext(basename(res_file)))
  }
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }

  telfile_cmd <- c2d_vh_detect_run_telfile(params$VH_run_telfile_cmd)
  env_bat     <- c2d_vh_detect_telemac_env(params$VH_telemac_env_bat)
  py_bin <- if (!c2d_vh_can_use_telemac_bat(params$VH_python_exe)) {
    tryCatch(c2d_vh_detect_python(params$VH_python_exe), error = function(e) NULL)
  } else {
    NULL
  }

  extra_pluie_dirs <- character(0)
  if (exists("dsnPluie", envir = .GlobalEnv, inherits = FALSE)) {
    dp <- get("dsnPluie", envir = .GlobalEnv, inherits = FALSE)
    if (!is.null(dp) && nzchar(dp) && dir.exists(dp)) extra_pluie_dirs <- dp
  }

  zone_path <- c2d_vh_detect_nearby_vector(
    params$VH_valid_zone_file, res_file,
    c("Step_Cartino2d_2_Valid_Calcul.gpkg", "Step_Cartino2d_2_Valid_Calcul.shp"),
    "VH_valid_zone_file"
  )
  oh_path <- c2d_vh_detect_nearby_vector(
    params$VH_ouv_hydrau_file, res_file,
    c("OuvHydrau_PtDebFin.gpkg", "OuvHydrau_PtDebFin.shp"),
    "VH_ouv_hydrau_file"
  )
  bottom_clean_path <- c2d_vh_detect_nearby_pattern(
    params$VH_bottom_clean_file, res_file,
    c("_Bottom_m\\.gpkg$", "_Bottom_m\\.tif$"),
    "VH_bottom_clean_file"
  )
  mnt_nat_path <- c2d_vh_detect_nearby_pattern(
    params$VH_mnt_nat_file, res_file,
    c("^MNT\\.vrt$", "_MNT\\.vrt$"),
    "VH_mnt_nat_file"
  )
  mnt_final_path <- c2d_vh_detect_nearby_pattern(
    params$VH_mnt_final_file, res_file,
    c("^MNTFinal\\.gpkg$", "^MNTFinal\\.tif$"),
    "VH_mnt_final_file"
  )
  rain_txt_name <- paste0(tools::file_path_sans_ext(basename(res_file)), ".txt")
  pluie_path <- c2d_vh_detect_nearby_vector(
    params$VH_pluie_file, res_file,
    c(rain_txt_name),
    "VH_pluie_file",
    extra_dirs = extra_pluie_dirs
  )

  doss_qml <- c2d_vh_get_doss_qml()
  primary_logos <- unlist(params$VH_logo_file, use.names = FALSE)
  primary_logos <- primary_logos[!is.na(primary_logos) & nzchar(primary_logos)]
  if (length(primary_logos) == 0L) {
    def_logo <- c2d_vh_default_logo(c2d_dir, doss_qml)
    if (!is.null(def_logo) && nzchar(def_logo)) primary_logos <- def_logo
  }
  extra_logos <- unlist(params$VH_logos_extra, use.names = FALSE)
  extra_logos <- extra_logos[!is.na(extra_logos) & nzchar(extra_logos)]
  logos_resolved <- vapply(
    unique(c(primary_logos, extra_logos)),
    function(p) c2d_vh_resolve_resource_path(p, c2d_dir),
    character(1L)
  )
  logos_resolved <- unname(logos_resolved[!is.na(logos_resolved) & nzchar(logos_resolved)])
  logo_resolved <- if (length(logos_resolved) > 0L) logos_resolved[1L] else NULL

  templates_raw <- if (!is.null(params$VH_templates)) {
    params$VH_templates
  } else {
    c2d_vh_default_templates(c2d_dir, doss_qml, include_qpt = FALSE)
  }
  templates_resolved <- lapply(templates_raw, function(tpl) {
    tpl$qml <- c2d_vh_resolve_resource_path(tpl$qml, c2d_dir)
    tpl
  })

  res_to_render <- res_file
  if (isTRUE(params$VH_do_alter_html)) {
    res_to_render <- c2d_vh_run_alter(
      res_file, out_dir, params$VH_alter_vars_html, telfile_cmd,
      env_bat = env_bat, py_bin = py_bin, user_python = params$VH_python_exe, tag = "Cartino2D Dashboard"
    )
  }

  crs_epsg <- if (exists("EPSG", envir = .GlobalEnv, inherits = FALSE)) {
    as.integer(get("EPSG", envir = .GlobalEnv, inherits = FALSE))
  } else {
    2154L
  }
  titre_evt <- c2d_vh_build_title(params, contour = contour, res_file = res_file)

  cfg <- list(
    res_file            = normalizePath(res_to_render, winslash = "/"),
    out_dir             = normalizePath(out_dir, winslash = "/"),
    valid_zone_file     = zone_path,
    ouv_hydrau_file     = oh_path,
    ouv_hydrau_buf_m    = as.numeric(params$VH_ouv_hydrau_buf_m),
    bottom_clean_file   = bottom_clean_path,
    mnt_nat_file        = mnt_nat_path,
    mnt_final_file      = mnt_final_path,
    show_runoff_inset   = isTRUE(params$VH_show_runoff_inset),
    runoff_var          = params$VH_runoff_var,
    pluie_file          = pluie_path,
    logo_file           = logo_resolved,
    logo_files          = as.list(logos_resolved),
    crs_epsg            = crs_epsg,
    t0_override         = params$VH_t0_override,
    titre_evt           = titre_evt,
    fps_defaut          = as.integer(params$VH_fps_defaut_html),
    mode_rendu          = params$VH_mode_rendu_html,
    standalone_html     = isTRUE(params$VH_standalone_html),
    max_frames          = if (is.null(params$VH_max_frames)) NULL else as.integer(params$VH_max_frames),
    n_workers           = if (is.null(params$VH_n_workers)) NULL else as.integer(params$VH_n_workers),
    templates           = templates_resolved,
    couches_temporelles = params$VH_couches_temporelles,
    radar_ext_path        = params$VH_radar_ext_path,
    radar_buffer_km       = as.numeric(params$VH_radar_buffer_km),
    radar_palette         = params$VH_radar_palette,
    pluvios_sources       = params$VH_pluvios_sources,
    auto_download_mf_6min = isTRUE(params$VH_auto_download_mf_6min),
    meteo_cache_dir       = if (!is.null(params$VH_meteo_cache_dir) && nzchar(params$VH_meteo_cache_dir)) normalizePath(params$VH_meteo_cache_dir, winslash = "/", mustWork = FALSE) else file.path(normalizePath(dsnlayerC, winslash = "/", mustWork = FALSE), "_Cache_Meteo"),
    infoclimat_api_key    = params$VH_infoclimat_api_key,
    ffmpeg_exe            = tryCatch(c2d_vh_detect_ffmpeg(params$VH_ffmpeg_exe), error = function(e) NULL)
  )

  cfg_path  <- c2d_dash_write_config(cfg, out_dir)
  py_script <- file.path(c2d_dir, "Cartino2D_Etape18_Dashboard_python.py")
  c2d_vh_run_python_script(
    py_script, cfg_path, out_dir,
    user_python = params$VH_python_exe, env_bat = env_bat,
    label = "Generation overlays & dashboard HTML", tag = "Cartino2D Dashboard"
  )

  dash_html <- file.path(out_dir, "dashboard.html")
  dash_bat  <- file.path(out_dir, "ouvrir_dashboard.bat")
  message("[Cartino2D Dashboard] Termine : ", normalizePath(dash_html, winslash = "/", mustWork = FALSE))
  message("[Cartino2D Dashboard] Lanceur (enregistrement video dans ce dossier) : ", normalizePath(dash_bat, winslash = "/", mustWork = FALSE))
  invisible(dash_html)
}

executer_etape_dashboard <- function(res_file = NULL, out_dir = NULL, param_file = NULL) {
  .c2d_dash_ensure_utils()
  if (is.null(res_file) || !nzchar(res_file)) {
    res_file <- file.choose()
  }
  params <- c2d_vh_load_params(param_file = param_file)
  Etape18_Dashboard(res_file = res_file, dsnlayerC = dirname(res_file), params = params, out_dir = out_dir)
}
