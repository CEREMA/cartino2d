# ==============================================================================
# Cartino2D - Etape 17 : Generation video (Telemac .res + couches temporelles)
# ==============================================================================
# Integre au pilotage Cartino2D (Etape 14 du menu C2D_RUN.R) et utilisable en
# mode autonome via executer_etape_video().
# Les parametres utilisateur se trouvent dans C2D_ParamUser/C2D_ParamVideoHTML*.R
# ==============================================================================

.c2d_vid_detect_dir <- function() {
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
  if (file.exists("C2D/Cartino2D_Etape17_Video_python.py")) {
    return(normalizePath("C2D", winslash = "/", mustWork = FALSE))
  }
  normalizePath(".", winslash = "/", mustWork = FALSE)
}

.c2d_video_script_dir <- .c2d_vid_detect_dir()

.c2d_vid_ensure_utils <- function() {
  if (exists("c2d_vh_load_params", mode = "function")) return(invisible(TRUE))
  c2d_dir <- if (exists("chem_routine", envir = .GlobalEnv, inherits = FALSE)) {
    file.path(get("chem_routine", envir = .GlobalEnv, inherits = FALSE), "C2D")
  } else {
    .c2d_video_script_dir
  }
  utils_path <- file.path(c2d_dir, "Cartino2D_VideoHTML_Utils.R")
  if (!file.exists(utils_path)) {
    stop("Fichier utilitaire introuvable : ", utils_path)
  }
  source(utils_path, encoding = "utf-8")
  invisible(TRUE)
}

c2d_vid_write_config <- function(cfg_list, out_dir_path) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Le package R 'jsonlite' est requis (install.packages('jsonlite')).")
  }
  cfg_path <- file.path(out_dir_path, "config_video.json")
  jsonlite::write_json(cfg_list, path = cfg_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
  normalizePath(cfg_path, winslash = "/")
}

c2d_vid_run_python_render <- function(py_bin, py_script, cfg_path) {
  if (!file.exists(py_script)) stop("Script Python introuvable : ", py_script)
  cmd <- sprintf('"%s" "%s" "%s"', py_bin, py_script, cfg_path)
  c2d_vh_run_system_checked(cmd, "Rendu Python des frames", tag = "Cartino2D Video")
}

c2d_vid_run_pyqgis_render <- function(qgis_runner, py_script, cfg_path) {
  if (!file.exists(py_script)) stop("Script PyQGIS introuvable : ", py_script)
  if (identical(qgis_runner$type, "bat")) {
    cmd <- sprintf('"%s" "%s" "%s"', qgis_runner$bin, py_script, cfg_path)
  } else {
    cmd <- sprintf('cmd /c ""%s" && "%s" "%s" "%s""', qgis_runner$env, qgis_runner$bin, py_script, cfg_path)
  }
  c2d_vh_run_system_checked(cmd, "Rendu PyQGIS des frames", tag = "Cartino2D Video")
}

c2d_vid_run_ffmpeg <- function(ffmpeg_bin, out_dir_path, template_names, fps_val, mode) {
  combined_dir <- file.path(out_dir_path, "frames_combined")
  if (identical(mode, "hstack") && dir.exists(combined_dir) &&
      length(list.files(combined_dir, pattern = "^frame_\\d+\\.png$")) > 0L) {
    final_mp4      <- file.path(out_dir_path, "video_finale_hstack.mp4")
    frames_pattern <- file.path(combined_dir, "frame_%05d.png")
    cmd <- sprintf(
      '"%s" -y -framerate %d -i "%s" -c:v libx264 -pix_fmt yuv420p -vf "pad=ceil(iw/2)*2:ceil(ih/2)*2" "%s"',
      ffmpeg_bin, as.integer(fps_val), frames_pattern, final_mp4
    )
    c2d_vh_run_system_checked(cmd, "Encodage video finale combinee", tag = "Cartino2D Video")
    return(c(finale = final_mp4))
  }

  mp4_files <- character(length(template_names))
  names(mp4_files) <- template_names

  for (tpl in template_names) {
    frames_pattern <- file.path(out_dir_path, paste0("frames_", tpl), "frame_%05d.png")
    mp4_out        <- file.path(out_dir_path, paste0("video_", tpl, ".mp4"))
    cmd <- sprintf(
      '"%s" -y -framerate %d -i "%s" -c:v libx264 -pix_fmt yuv420p -vf "pad=ceil(iw/2)*2:ceil(ih/2)*2" "%s"',
      ffmpeg_bin, as.integer(fps_val), frames_pattern, mp4_out
    )
    c2d_vh_run_system_checked(cmd, paste0("Encodage video ", tpl), tag = "Cartino2D Video")
    mp4_files[tpl] <- mp4_out
  }

  if (identical(mode, "none") || length(mp4_files) < 2L) {
    return(mp4_files)
  }

  final_mp4 <- file.path(out_dir_path, paste0("video_finale_", mode, ".mp4"))
  if (mode %in% c("hstack", "vstack")) {
    inputs_cmd <- paste(sprintf('-i "%s"', mp4_files), collapse = " ")
    n_in       <- length(mp4_files)
    cmd <- sprintf(
      '"%s" -y %s -filter_complex "%s=inputs=%d" -c:v libx264 -pix_fmt yuv420p "%s"',
      ffmpeg_bin, inputs_cmd, mode, n_in, final_mp4
    )
    c2d_vh_run_system_checked(cmd, paste0("Fusion ffmpeg (", mode, ")"), tag = "Cartino2D Video")
  } else if (identical(mode, "concat")) {
    list_txt <- file.path(out_dir_path, "concat_list.txt")
    writeLines(sprintf("file '%s'", normalizePath(mp4_files, winslash = "/")), con = list_txt)
    cmd <- sprintf(
      '"%s" -y -f concat -safe 0 -i "%s" -c copy "%s"',
      ffmpeg_bin, list_txt, final_mp4
    )
    c2d_vh_run_system_checked(cmd, "Fusion ffmpeg (concat)", tag = "Cartino2D Video")
  } else {
    stop("VH_fusion_mode inconnu : ", mode, " (attendu: hstack, vstack, concat, none)")
  }

  c(mp4_files, finale = final_mp4)
}

c2d_vid_compute_final_target_px <- function(format_val) {
  if (is.null(format_val) || identical(format_val, "auto")) {
    return(list(w = NULL, h = NULL))
  }
  if (identical(format_val, "ppt_16_9")) {
    return(list(w = 1920L, h = 1080L))
  }
  if (identical(format_val, "ppt_4_3")) {
    return(list(w = 1440L, h = 1080L))
  }
  stop("VH_format_video inconnu : ", format_val, " (attendu: 'ppt_16_9', 'ppt_4_3', 'auto')")
}

c2d_vid_compute_template_target_px <- function(format_val, fusion_val, n_tpl) {
  final_px <- c2d_vid_compute_final_target_px(format_val)
  if (is.null(final_px$w)) {
    return(list(w = NULL, h = NULL))
  }
  final_w <- final_px$w
  final_h <- final_px$h

  make_even <- function(v) as.integer(floor(v / 2) * 2L)
  if (n_tpl >= 2L && identical(fusion_val, "hstack")) {
    return(list(w = make_even(final_w / n_tpl), h = final_h))
  }
  if (n_tpl >= 2L && identical(fusion_val, "vstack")) {
    return(list(w = final_w, h = make_even(final_h / n_tpl)))
  }
  list(w = final_w, h = final_h)
}

Etape17_Video <- function(res_file, dsnlayerC = dirname(res_file), contour = NULL, params = NULL, out_dir = NULL) {
  .c2d_vid_ensure_utils()
  if (is.null(res_file) || !nzchar(res_file) || !file.exists(res_file)) {
    stop("Fichier .res introuvable : ", res_file)
  }

  c2d_dir <- c2d_vh_get_c2d_dir()
  if (is.null(params)) {
    params <- c2d_vh_load_params()
  }

  sous_doss <- if (!is.null(params$VH_sous_dossier_video) && nzchar(params$VH_sous_dossier_video)) {
    params$VH_sous_dossier_video
  } else {
    "Videos"
  }
  if (is.null(out_dir) || !nzchar(out_dir)) {
    out_dir <- file.path(dsnlayerC, sous_doss, tools::file_path_sans_ext(basename(res_file)))
  }
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }

  moteur_rendu <- if (!is.null(params$VH_moteur_rendu)) params$VH_moteur_rendu else "python"
  ffmpeg_bin   <- c2d_vh_detect_ffmpeg(params$VH_ffmpeg_exe)
  telfile_cmd  <- c2d_vh_detect_run_telfile(params$VH_run_telfile_cmd)
  env_bat      <- c2d_vh_detect_telemac_env(params$VH_telemac_env_bat)
  py_bin <- if (!c2d_vh_can_use_telemac_bat(params$VH_python_exe) &&
                (identical(moteur_rendu, "python") || isTRUE(params$VH_do_alter_video))) {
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
  logo_resolved <- if (!is.null(params$VH_logo_file) && nzchar(params$VH_logo_file)) {
    c2d_vh_resolve_resource_path(params$VH_logo_file, c2d_dir)
  } else {
    c2d_vh_default_logo(c2d_dir, doss_qml)
  }
  fond_resolved <- c2d_vh_resolve_resource_path(params$VH_fond_carte_file, c2d_dir)

  templates_raw <- if (!is.null(params$VH_templates)) {
    params$VH_templates
  } else {
    c2d_vh_default_templates(c2d_dir, doss_qml, include_qpt = identical(moteur_rendu, "pyqgis"))
  }
  templates_resolved <- lapply(templates_raw, function(tpl) {
    tpl$qml <- c2d_vh_resolve_resource_path(tpl$qml, c2d_dir)
    if (!is.null(tpl$qpt)) tpl$qpt <- c2d_vh_resolve_resource_path(tpl$qpt, c2d_dir)
    tpl
  })

  res_to_render <- res_file
  if (isTRUE(params$VH_do_alter_video)) {
    res_to_render <- c2d_vh_run_alter(
      res_file, out_dir, params$VH_alter_vars_video, telfile_cmd,
      env_bat = env_bat, py_bin = py_bin, user_python = params$VH_python_exe, tag = "Cartino2D Video"
    )
  }

  crs_epsg <- if (exists("EPSG", envir = .GlobalEnv, inherits = FALSE)) {
    as.integer(get("EPSG", envir = .GlobalEnv, inherits = FALSE))
  } else {
    2154L
  }
  titre_evt <- c2d_vh_build_title(params, contour = contour, res_file = res_file)

  format_video <- if (!is.null(params$VH_format_video)) params$VH_format_video else "ppt_16_9"
  fusion_mode  <- if (!is.null(params$VH_fusion_mode)) params$VH_fusion_mode else "hstack"
  final_px     <- c2d_vid_compute_final_target_px(format_video)
  target_px    <- c2d_vid_compute_template_target_px(format_video, fusion_mode, length(templates_resolved))

  cfg <- list(
    res_file            = normalizePath(res_to_render, winslash = "/"),
    out_dir             = normalizePath(out_dir, winslash = "/"),
    fusion_mode         = fusion_mode,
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
    basemap_source      = params$VH_basemap_source,
    fond_carte_file     = fond_resolved,
    basemap_blur        = as.integer(params$VH_basemap_blur),
    basemap_alpha       = as.numeric(params$VH_basemap_alpha),
    hillshade_z_factor  = as.numeric(params$VH_hillshade_z_factor),
    crs_epsg            = crs_epsg,
    t0_override         = params$VH_t0_override,
    titre_evt           = titre_evt,
    dpi                 = as.integer(params$VH_dpi),
    target_w_px         = target_px$w,
    target_h_px         = target_px$h,
    final_w_px          = final_px$w,
    final_h_px          = final_px$h,
    max_frames          = if (is.null(params$VH_max_frames)) NULL else as.integer(params$VH_max_frames),
    n_workers           = if (is.null(params$VH_n_workers)) NULL else as.integer(params$VH_n_workers),
    templates           = templates_resolved,
    couches_temporelles = params$VH_couches_temporelles
  )

  cfg_path <- c2d_vid_write_config(cfg, out_dir)

  if (identical(moteur_rendu, "python")) {
    py_script <- file.path(c2d_dir, "Cartino2D_Etape17_Video_python.py")
    c2d_vh_run_python_script(
      py_script, cfg_path, out_dir,
      user_python = params$VH_python_exe, env_bat = env_bat,
      label = "Rendu Python des frames", tag = "Cartino2D Video"
    )
  } else if (identical(moteur_rendu, "pyqgis")) {
    qgis_runner <- c2d_vh_detect_qgis_runner(params$VH_qgis_dir)
    py_script   <- file.path(c2d_dir, "Cartino2D_Etape17_Video_pyqgis.py")
    c2d_vid_run_pyqgis_render(qgis_runner, py_script, cfg_path)
  } else {
    stop("VH_moteur_rendu inconnu : ", moteur_rendu, " (attendu: 'python' ou 'pyqgis')")
  }

  outputs <- c2d_vid_run_ffmpeg(ffmpeg_bin, out_dir, names(templates_resolved), params$VH_fps, fusion_mode)

  message("[Cartino2D Video] Termine. Fichiers generes :")
  print(outputs)
  invisible(outputs)
}

executer_etape_video <- function(res_file = NULL, out_dir = NULL, param_file = NULL) {
  .c2d_vid_ensure_utils()
  if (is.null(res_file) || !nzchar(res_file)) {
    res_file <- file.choose()
  }
  params <- c2d_vh_load_params(param_file = param_file)
  Etape17_Video(res_file = res_file, dsnlayerC = dirname(res_file), params = params, out_dir = out_dir)
}
