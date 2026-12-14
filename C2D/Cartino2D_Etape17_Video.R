# ==============================================================================
# Cartino2D - Etape 17 : Generation video (Telemac .res + couches temporelles)
# ==============================================================================

# ------------------------------------------------------------------------------
# PARAMETRES UTILISATEUR
# ------------------------------------------------------------------------------

# Fichier resultat Telemac (.res) et dossier de sortie
res_file <- "D:/Cartino2D/MonCalcul/r2d_resultat.res"
out_dir  <- "D:/Cartino2D/MonCalcul/video_out"

# Allegement prealable du .res via run_telfile.py alter (TRUE/FALSE)
do_alter   <- TRUE
alter_vars <- c("HAUTEUR D'EAU", "DEBIT LINEIQUE")

# Origine temporelle : NULL = lecture automatique dans le .res,
# sinon chaine "YYYY-MM-DD HH:MM:SS"
t0_override <- NULL

# Titre injecte dans le label "titre a modifier" du template .qpt
titre_evt <- "Intemperies 19-20 Octobre 2026"

# Templates QGIS (.qpt) a rendre (ordre conserve pour la fusion)
templates <- list(
  HSF = list(
    qpt     = "D:/Nabil/VIDEOS8CALCULS/Spatial_HSF.qpt",
    qml     = NULL,
    dataset = NULL
  ),
  HWH = list(
    qpt     = "D:/Nabil/VIDEOS8CALCULS/Spatial_HWH.qpt",
    qml     = NULL,
    dataset = NULL
  )
)

# Mode de fusion des videos : "hstack", "vstack", "concat", ou "none"
fusion_mode <- "hstack"

# Parametres d'export image / video
fps        <- 5L
dpi        <- 150L
max_frames <- NULL  # NULL = tous les pas de temps ; entier (ex: 10L) pour test rapide

# Couches vectorielles temporelles (0 a N couches, en plus du .res)
# - col_date    : colonne date (ou date+heure si col_heure = NULL)
# - col_heure   : colonne heure separee (NULL si une seule colonne)
# - format_dt   : NULL = detection auto, sinon format strptime (ex: "%d/%m/%Y %H:%M:%S")
# - mode        : "cumulatif" (reste visible apres apparition) ou "fenetre"
# - fenetre_min : demi-largeur en minutes si mode == "fenetre"
# - qml         : chemin vers style QGIS optionnel (NULL si style par defaut)
couches_temporelles <- list(
  list(
    nom         = "Interventions_Pompiers",
    path        = "D:/Cartino2D/Intemp\u00e9ries du 19 et 20 octobre 2026/bd_eau_13.shp",
    col_date    = "date",
    col_heure   = "heure",
    format_dt   = NULL,
    mode        = "cumulatif",
    fenetre_min = 15,
    qml         = NULL
  )
)

# Chemins outils externes (NULL = detection automatique)
qgis_dir        <- NULL
ffmpeg_exe      <- NULL
run_telfile_cmd <- NULL

# ------------------------------------------------------------------------------
# FONCTIONS UTILITAIRES
# ------------------------------------------------------------------------------

get_script_dir <- function() {
  cmd_args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", cmd_args, value = TRUE)
  if (length(file_arg) > 0L) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1L]), winslash = "/")))
  }
  if (file.exists("C2D/Cartino2D_Etape17_Video_pyqgis.py")) {
    return(normalizePath("C2D", winslash = "/"))
  }
  normalizePath(".", winslash = "/")
}

detect_qgis_runner <- function(user_qgis_dir = NULL) {
  candidates <- character(0)
  if (!is.null(user_qgis_dir) && nzchar(user_qgis_dir)) {
    candidates <- c(user_qgis_dir)
  } else {
    pf_qgis <- Sys.glob("C:/Program Files/QGIS*")
    if (length(pf_qgis) > 0L) {
      candidates <- c(candidates, sort(pf_qgis, decreasing = TRUE))
    }
    candidates <- c(candidates, "C:/OSGeo4W", "C:/OSGeo4W64")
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
  stop("Installation QGIS introuvable. Renseignez 'qgis_dir' en entete.")
}

detect_ffmpeg <- function(user_ffmpeg = NULL) {
  if (!is.null(user_ffmpeg) && nzchar(user_ffmpeg) && file.exists(user_ffmpeg)) {
    return(normalizePath(user_ffmpeg, winslash = "/"))
  }
  from_path <- Sys.which("ffmpeg")
  if (nzchar(from_path)) {
    return(normalizePath(from_path, winslash = "/"))
  }
  known <- c(
    "C:/Program Files/Shotcut/ffmpeg.exe",
    "C:/OSGeo4W/bin/ffmpeg.exe",
    "C:/ffmpeg/bin/ffmpeg.exe"
  )
  for (p in known) {
    if (file.exists(p)) return(normalizePath(p, winslash = "/"))
  }
  stop("ffmpeg.exe introuvable. Renseignez 'ffmpeg_exe' en entete.")
}

detect_run_telfile <- function(user_cmd = NULL) {
  if (!is.null(user_cmd) && nzchar(user_cmd)) {
    return(user_cmd)
  }
  from_path <- Sys.which("run_telfile.py")
  if (nzchar(from_path)) {
    return(normalizePath(from_path, winslash = "/"))
  }
  "run_telfile.py"
}

run_system_checked <- function(cmd, label) {
  message("[Cartino2D Video] ", label, " : ", cmd)
  status <- system(cmd)
  if (!identical(status, 0L)) {
    stop("Echec (", label, "), code retour = ", status)
  }
}

run_alter <- function(res_in, out_dir_path, vars, telfile_cmd) {
  res_light <- file.path(out_dir_path, paste0(tools::file_path_sans_ext(basename(res_in)), "_light.res"))
  vars_arg  <- paste(vars, collapse = ",")
  cmd <- sprintf(
    '%s alter "%s" "%s" --vars "%s"',
    shQuote(telfile_cmd),
    normalizePath(res_in, winslash = "/", mustWork = TRUE),
    normalizePath(res_light, winslash = "/", mustWork = FALSE),
    vars_arg
  )
  run_system_checked(cmd, "Allegement .res (alter)")
  if (!file.exists(res_light)) {
    stop("Le fichier allege n'a pas ete cree : ", res_light)
  }
  res_light
}

write_video_config <- function(cfg_list, out_dir_path) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Le package R 'jsonlite' est requis (install.packages('jsonlite')).")
  }
  cfg_path <- file.path(out_dir_path, "config_video.json")
  jsonlite::write_json(cfg_list, path = cfg_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
  normalizePath(cfg_path, winslash = "/")
}

run_pyqgis_render <- function(qgis_runner, py_script, cfg_path) {
  if (!file.exists(py_script)) {
    stop("Script PyQGIS introuvable : ", py_script)
  }
  if (identical(qgis_runner$type, "bat")) {
    cmd <- sprintf('"%s" "%s" "%s"', qgis_runner$bin, py_script, cfg_path)
  } else {
    cmd <- sprintf('cmd /c ""%s" && "%s" "%s" "%s""', qgis_runner$env, qgis_runner$bin, py_script, cfg_path)
  }
  run_system_checked(cmd, "Rendu PyQGIS des frames")
}

run_ffmpeg_video <- function(ffmpeg_bin, out_dir_path, template_names, fps_val, mode) {
  mp4_files <- character(length(template_names))
  names(mp4_files) <- template_names

  for (tpl in template_names) {
    frames_pattern <- file.path(out_dir_path, paste0("frames_", tpl), "frame_%05d.png")
    mp4_out        <- file.path(out_dir_path, paste0("video_", tpl, ".mp4"))
    cmd <- sprintf(
      '"%s" -y -framerate %d -i "%s" -c:v libx264 -pix_fmt yuv420p -vf "pad=ceil(iw/2)*2:ceil(ih/2)*2" "%s"',
      ffmpeg_bin, as.integer(fps_val), frames_pattern, mp4_out
    )
    run_system_checked(cmd, paste0("Encodage video ", tpl))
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
    run_system_checked(cmd, paste0("Fusion ffmpeg (", mode, ")"))
  } else if (identical(mode, "concat")) {
    list_txt <- file.path(out_dir_path, "concat_list.txt")
    writeLines(sprintf("file '%s'", normalizePath(mp4_files, winslash = "/")), con = list_txt)
    cmd <- sprintf(
      '"%s" -y -f concat -safe 0 -i "%s" -c copy "%s"',
      ffmpeg_bin, list_txt, final_mp4
    )
    run_system_checked(cmd, "Fusion ffmpeg (concat)")
  } else {
    stop("fusion_mode inconnu : ", mode, " (attendu: hstack, vstack, concat, none)")
  }

  c(mp4_files, finale = final_mp4)
}

# ------------------------------------------------------------------------------
# EXECUTION PRINCIPALE
# ------------------------------------------------------------------------------

executer_etape_video <- function() {
  if (!file.exists(res_file)) {
    stop("Fichier .res introuvable : ", res_file)
  }
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE)
  }

  qgis_runner <- detect_qgis_runner(qgis_dir)
  ffmpeg_bin  <- detect_ffmpeg(ffmpeg_exe)
  telfile_cmd <- detect_run_telfile(run_telfile_cmd)

  res_to_render <- res_file
  if (isTRUE(do_alter)) {
    res_to_render <- run_alter(res_file, out_dir, alter_vars, telfile_cmd)
  }

  cfg <- list(
    res_file            = normalizePath(res_to_render, winslash = "/"),
    out_dir             = normalizePath(out_dir, winslash = "/"),
    t0_override         = t0_override,
    titre_evt           = titre_evt,
    dpi                 = as.integer(dpi),
    max_frames          = if (is.null(max_frames)) NULL else as.integer(max_frames),
    templates           = templates,
    couches_temporelles = couches_temporelles
  )

  cfg_path  <- write_video_config(cfg, out_dir)
  py_script <- file.path(get_script_dir(), "Cartino2D_Etape17_Video_pyqgis.py")

  run_pyqgis_render(qgis_runner, py_script, cfg_path)
  outputs <- run_ffmpeg_video(ffmpeg_bin, out_dir, names(templates), fps, fusion_mode)

  message("[Cartino2D Video] Termine. Fichiers generes :")
  print(outputs)
  invisible(outputs)
}

if (sys.nframe() == 0L) {
  executer_etape_video()
}
