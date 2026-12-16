# ==============================================================================
# Cartino2D - Etape 17 : Generation video (Telemac .res + couches temporelles)
# ==============================================================================

# ------------------------------------------------------------------------------
# PARAMETRES UTILISATEUR
# ------------------------------------------------------------------------------

# Fichier resultat Telemac (.res) et dossier de sortie
res_file <- "D:/Cartino2D/MonCalcul/r2d_resultat.res"
out_dir  <- "D:/Cartino2D/MonCalcul/video_out"

# Zone de calcul valide (.gpkg ou .shp) pour decouper et cadrer la carte
# NULL = recherche auto de Step_Cartino2d_2_Valid_Calcul.gpkg/.shp pres du .res
valid_zone_file <- NULL

# Ouvrages hydrauliques (anti-trous Etape 8 : max(FREE SURFACE - Bottom_clean, 0))
# - ouv_hydrau_file   : NULL = recherche auto de OuvHydrau_PtDebFin.shp/.gpkg
# - bottom_clean_file : NULL = recherche auto de *_Bottom_m.gpkg (rebouche Etape 8)
# - mnt_nat_file      : NULL = recherche auto de MNT.vrt / *_MNT.vrt (MNT naturel sans trous OH)
# - mnt_final_file    : NULL = recherche auto de MNTFinal.gpkg (resolution >= 1 m uniquement)
ouv_hydrau_file   <- NULL
ouv_hydrau_buf_m  <- 15
bottom_clean_file <- NULL
mnt_nat_file      <- NULL
mnt_final_file    <- NULL

# Encarts pluie/ruissellement (palette Meteo-France) :
# - ACC RUNOFF (cumul) + RUNOFF (lame/pas) + carte pluie brute + hyetogramme
# pluie_file : chemin vers le .txt de pluie spatialisee (NULL = recherche auto <res>.txt)
show_runoff_inset <- TRUE
runoff_var        <- "ACC RUNOFF"
pluie_file        <- NULL

# Habillage visuel : logo Cerema, fond de carte floute et ombre portee
# - logo_file       : logo en haut a gauche (NULL = aucun logo)
# - basemap_source  : "auto" (IGN Ortho -> Plan IGN -> OSM -> hillshade MNT),
#                     "ign_ortho", "ign_plan", "osm", "hillshade", "none"
# - fond_carte_file : raster local (GeoTIFF/VRT) prioritaire si renseigne
# - basemap_blur    : rayon de flou en pixels (0 = net)
# - basemap_alpha   : opacite du fond de carte (0..1)
# - crs_epsg        : code EPSG du maillage (defaut 2154 = Lambert 93)
logo_file       <- "C2D/_Cartino2D_Qml_et_autre/VIDEOS/Logo RF Cerema horizontal.jpg"
basemap_source  <- "auto"
fond_carte_file <- NULL
basemap_blur       <- 2L
basemap_alpha      <- 0.55
hillshade_z_factor <- 3.5  # Exageration verticale du hillshade MNT multiplie a la basemap (0 = desactive)
crs_epsg        <- 2154L

# Moteur de rendu :
# - "python" : Python pur (numpy + matplotlib, sans QGIS, rapide)
# - "pyqgis" : QGIS headless avec template .qpt
moteur_rendu <- "python"

# Allegement prealable du .res via run_telfile.py alter (TRUE/FALSE)
do_alter   <- TRUE
alter_vars <- c("WATER DEPTH", "SCALAR FLOWRATE")

# Origine temporelle : NULL = lecture automatique dans le .res,
# sinon chaine "YYYY-MM-DD HH:MM:SS"
t0_override <- NULL

# Titre injecte dans le bandeau haut (jusqu'a 3 lignes separees par \n)
# Ex: "Evenement: 19-20 Octobre 2026\nCommune: Port-de-Bouc\nSecteur: C0012"
titre_evt <- "Evenement: 19-20 Octobre 2026\nCommune: Port-de-Bouc\nSecteur: Cartino2D"

# Variables / styles a rendre (ordre conserve pour la fusion)
# En mode "python" : utilise 'dataset' et 'qml' (styles Etape 8 Cartino2D)
# En mode "pyqgis" : utilise aussi 'qpt'
templates <- list(
  HSF = list(
    dataset = "SCALAR FLOWRATE",
    qml     = "C2D/_Cartino2D_Qml_et_autre/HSF_m2_s.qml",
    qpt     = "D:/Nabil/VIDEOS8CALCULS/Spatial_HSF.qpt"
  ),
  HWH = list(
    dataset = "WATER DEPTH",
    qml     = "C2D/_Cartino2D_Qml_et_autre/HWH_m.qml",
    qpt     = "D:/Nabil/VIDEOS8CALCULS/Spatial_HWH.qpt"
  )
)

# Mode de fusion des videos : "hstack", "vstack", "concat", ou "none"
fusion_mode <- "hstack"

# Format video cible :
# - "ppt_16_9" : 1920 x 1080 (diapositive PowerPoint 16:9 standard)
# - "ppt_4_3"  : 1440 x 1080 (diapositive PowerPoint 4:3)
# - "auto"     : libre selon l'emprise du bassin
format_video <- "ppt_16_9"

# Parametres d'export image / video
fps        <- 5L
dpi        <- 150L
max_frames <- NULL  # NULL = tous les pas de temps ; entier (ex: 10L) pour test rapide
n_workers  <- NULL  # NULL = auto (min(coeurs - 1, 6)), 1L = sequentiel

# Couches vectorielles temporelles (0 a N couches, en plus du .res)
# - col_date    : colonne date (ou date+heure si col_heure = NULL)
# - col_heure   : colonne heure separee (NULL si une seule colonne)
# - format_dt   : NULL = detection auto, sinon format strptime (ex: "%d/%m/%Y %H:%M:%S")
# - mode        : "rouge_puis_vert" (rouge pendant fenetre_min min puis vert),
#                 "cumulatif" ou "fenetre"
# - fenetre_min : duree en minutes avant passage au vert (ou demi-fenetre)
# - qml         : chemin vers style QGIS optionnel (NULL si style par defaut)
couches_temporelles <- list(
  list(
    nom         = "Interventions (pompiers)",
    path        = "D:/Cartino2D/Intemp\u00e9ries du 19 et 20 octobre 2026/bd_eau_13.shp",
    col_date    = "date",
    col_heure   = "heure",
    format_dt   = NULL,
    mode        = "rouge_puis_vert",
    fenetre_min = 30,
    qml         = NULL
  )
)

# Chemins outils externes (NULL = detection automatique)
python_exe      <- NULL
qgis_dir        <- NULL
ffmpeg_exe      <- NULL
run_telfile_cmd <- NULL
telemac_env_bat <- NULL  # Ex: "C:/TELEMAC/v8p4/configs/pysource.bat"

# ------------------------------------------------------------------------------
# FONCTIONS UTILITAIRES
# ------------------------------------------------------------------------------

detect_current_script_dir <- function() {
  cmd_args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", cmd_args, value = TRUE)
  if (length(file_arg) > 0L) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1L]), winslash = "/")))
  }
  for (i in rev(seq_len(sys.nframe()))) {
    f_env <- sys.frame(i)
    if (!is.null(f_env$ofile) && nzchar(f_env$ofile)) {
      return(dirname(normalizePath(f_env$ofile, winslash = "/")))
    }
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    doc_path <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(doc_path) && file.exists(file.path(dirname(doc_path), "Cartino2D_Etape17_Video_python.py"))) {
      return(dirname(normalizePath(doc_path, winslash = "/")))
    }
  }
  if (exists("chem_routine", inherits = TRUE)) {
    cand <- file.path(get("chem_routine", inherits = TRUE), "C2D")
    if (file.exists(file.path(cand, "Cartino2D_Etape17_Video_python.py"))) {
      return(normalizePath(cand, winslash = "/"))
    }
  }
  if (file.exists("C2D/Cartino2D_Etape17_Video_python.py")) {
    return(normalizePath("C2D", winslash = "/"))
  }
  if (file.exists("Cartino2D_Etape17_Video_python.py")) {
    return(normalizePath(".", winslash = "/"))
  }
  normalizePath(".", winslash = "/")
}

.c2d_video_script_dir <- detect_current_script_dir()

get_script_dir <- function() {
  if (exists(".c2d_video_script_dir", inherits = TRUE) &&
      file.exists(file.path(.c2d_video_script_dir, "Cartino2D_Etape17_Video_python.py"))) {
    return(.c2d_video_script_dir)
  }
  detect_current_script_dir()
}

resolve_resource_path <- function(p, script_dir) {
  if (is.null(p) || !nzchar(p)) return(NULL)
  if (file.exists(p)) return(normalizePath(p, winslash = "/"))
  rel_script <- file.path(script_dir, sub("^C2D/", "", p))
  if (file.exists(rel_script)) return(normalizePath(rel_script, winslash = "/"))
  p
}

detect_python <- function(user_python = NULL) {
  if (!is.null(user_python) && nzchar(user_python) && file.exists(user_python)) {
    return(normalizePath(user_python, winslash = "/"))
  }
  for (cand in c("python", "python3")) {
    found <- Sys.which(cand)
    if (nzchar(found)) return(normalizePath(found, winslash = "/"))
  }
  stop("Python introuvable dans le PATH. Renseignez 'python_exe' en entete.")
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
    candidates <- c(candidates, "C:/OSGeo4W", "C:/OSGeo4W64", "C:/QGIS")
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

run_alter <- function(res_in, out_dir_path, vars, telfile_cmd, env_bat = NULL, py_bin = NULL) {
  res_light <- file.path(out_dir_path, paste0(tools::file_path_sans_ext(basename(res_in)), "_light.res"))
  vars_arg  <- paste(vars, collapse = ",")
  res_in_n  <- normalizePath(res_in, winslash = "/", mustWork = TRUE)
  res_out_n <- normalizePath(res_light, winslash = "/", mustWork = FALSE)

  is_py <- grepl("\\.py$", telfile_cmd, ignore.case = TRUE)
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
      py_exec <- if (!is.null(py_bin)) py_bin else detect_python(python_exe)
      sprintf('"%s" "%s"', py_exec, telfile_cmd)
    } else {
      shQuote(telfile_cmd)
    }
    cmd <- sprintf('%s alter "%s" "%s" --vars "%s"', telfile_call, res_in_n, res_out_n, vars_arg)
  }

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

run_python_render <- function(py_bin, py_script, cfg_path) {
  if (!file.exists(py_script)) {
    stop("Script Python introuvable : ", py_script)
  }
  cmd <- sprintf('"%s" "%s" "%s"', py_bin, py_script, cfg_path)
  run_system_checked(cmd, "Rendu Python des frames")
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
  combined_dir <- file.path(out_dir_path, "frames_combined")
  if (identical(mode, "hstack") && dir.exists(combined_dir) &&
      length(list.files(combined_dir, pattern = "^frame_\\d+\\.png$")) > 0L) {
    final_mp4      <- file.path(out_dir_path, "video_finale_hstack.mp4")
    frames_pattern <- file.path(combined_dir, "frame_%05d.png")
    cmd <- sprintf(
      '"%s" -y -framerate %d -i "%s" -c:v libx264 -pix_fmt yuv420p -vf "pad=ceil(iw/2)*2:ceil(ih/2)*2" "%s"',
      ffmpeg_bin, as.integer(fps_val), frames_pattern, final_mp4
    )
    run_system_checked(cmd, "Encodage video finale combinee")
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

detect_nearby_vector <- function(user_file = NULL, res_path = NULL, candidates = character(0), label = "fichier") {
  if (!is.null(user_file) && nzchar(user_file)) {
    if (!file.exists(user_file)) {
      stop(label, " introuvable : ", user_file)
    }
    return(normalizePath(user_file, winslash = "/"))
  }
  if (!is.null(res_path)) {
    res_dir <- dirname(res_path)
    search_dirs <- unique(c(res_dir, dirname(res_dir)))
    for (d in search_dirs) {
      for (fname in candidates) {
        cand <- file.path(d, fname)
        if (file.exists(cand)) {
          return(normalizePath(cand, winslash = "/"))
        }
      }
    }
  }
  NULL
}

detect_nearby_pattern <- function(user_file = NULL, res_path = NULL, patterns = character(0), label = "fichier") {
  if (!is.null(user_file) && nzchar(user_file)) {
    if (!file.exists(user_file)) {
      stop(label, " introuvable : ", user_file)
    }
    return(normalizePath(user_file, winslash = "/"))
  }
  if (!is.null(res_path)) {
    res_dir <- dirname(res_path)
    sub_dirs <- list.dirs(res_dir, recursive = FALSE, full.names = TRUE)
    search_dirs <- unique(c(res_dir, sub_dirs, dirname(res_dir)))
    for (pat in patterns) {
      for (d in search_dirs) {
        if (!dir.exists(d)) next
        hits <- list.files(d, pattern = pat, full.names = TRUE, ignore.case = TRUE)
        if (length(hits) > 0L) {
          return(normalizePath(hits[1L], winslash = "/"))
        }
      }
    }
  }
  NULL
}

compute_final_target_px <- function(format_val) {
  if (is.null(format_val) || identical(format_val, "auto")) {
    return(list(w = NULL, h = NULL))
  }
  if (identical(format_val, "ppt_16_9")) {
    return(list(w = 1920L, h = 1080L))
  }
  if (identical(format_val, "ppt_4_3")) {
    return(list(w = 1440L, h = 1080L))
  }
  stop("format_video inconnu : ", format_val, " (attendu: 'ppt_16_9', 'ppt_4_3', 'auto')")
}

compute_template_target_px <- function(format_val, fusion_val, n_tpl) {
  final_px <- compute_final_target_px(format_val)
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

executer_etape_video <- function() {
  if (!file.exists(res_file)) {
    stop("Fichier .res introuvable : ", res_file)
  }
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE)
  }

  script_dir  <- get_script_dir()
  ffmpeg_bin  <- detect_ffmpeg(ffmpeg_exe)
  telfile_cmd <- detect_run_telfile(run_telfile_cmd)
  zone_path   <- detect_nearby_vector(
    valid_zone_file, res_file,
    c("Step_Cartino2d_2_Valid_Calcul.gpkg", "Step_Cartino2d_2_Valid_Calcul.shp"),
    "valid_zone_file"
  )
  oh_path     <- detect_nearby_vector(
    ouv_hydrau_file, res_file,
    c("OuvHydrau_PtDebFin.shp", "OuvHydrau_PtDebFin.gpkg"),
    "ouv_hydrau_file"
  )
  bottom_clean_path <- detect_nearby_pattern(
    bottom_clean_file, res_file,
    c("_Bottom_m\\.gpkg$", "_Bottom_m\\.tif$"),
    "bottom_clean_file"
  )
  mnt_nat_path <- detect_nearby_pattern(
    mnt_nat_file, res_file,
    c("^MNT\\.vrt$", "_MNT\\.vrt$"),
    "mnt_nat_file"
  )
  mnt_final_path <- detect_nearby_pattern(
    mnt_final_file, res_file,
    c("^MNTFinal\\.gpkg$", "^MNTFinal\\.tif$"),
    "mnt_final_file"
  )
  rain_txt_name <- paste0(tools::file_path_sans_ext(basename(res_file)), ".txt")
  pluie_path  <- detect_nearby_vector(
    pluie_file, res_file,
    c(rain_txt_name),
    "pluie_file"
  )
  py_bin      <- if (identical(moteur_rendu, "python") || isTRUE(do_alter)) {
    tryCatch(detect_python(python_exe), error = function(e) NULL)
  } else {
    NULL
  }

  logo_resolved <- resolve_resource_path(logo_file, script_dir)
  fond_resolved <- resolve_resource_path(fond_carte_file, script_dir)

  templates_resolved <- lapply(templates, function(tpl) {
    tpl$qml <- resolve_resource_path(tpl$qml, script_dir)
    tpl
  })

  res_to_render <- res_file
  if (isTRUE(do_alter)) {
    res_to_render <- run_alter(
      res_file, out_dir, alter_vars, telfile_cmd,
      env_bat = telemac_env_bat, py_bin = py_bin
    )
  }

  final_px  <- compute_final_target_px(format_video)
  target_px <- compute_template_target_px(format_video, fusion_mode, length(templates_resolved))

  cfg <- list(
    res_file            = normalizePath(res_to_render, winslash = "/"),
    out_dir             = normalizePath(out_dir, winslash = "/"),
    fusion_mode         = fusion_mode,
    valid_zone_file     = zone_path,
    ouv_hydrau_file     = oh_path,
    ouv_hydrau_buf_m    = as.numeric(ouv_hydrau_buf_m),
    bottom_clean_file   = bottom_clean_path,
    mnt_nat_file        = mnt_nat_path,
    mnt_final_file      = mnt_final_path,
    show_runoff_inset   = isTRUE(show_runoff_inset),
    runoff_var          = runoff_var,
    pluie_file          = pluie_path,
    logo_file           = logo_resolved,
    basemap_source      = basemap_source,
    fond_carte_file     = fond_resolved,
    basemap_blur        = as.integer(basemap_blur),
    basemap_alpha       = as.numeric(basemap_alpha),
    hillshade_z_factor  = as.numeric(hillshade_z_factor),
    crs_epsg            = as.integer(crs_epsg),
    t0_override         = t0_override,
    titre_evt           = titre_evt,
    dpi                 = as.integer(dpi),
    target_w_px         = target_px$w,
    target_h_px         = target_px$h,
    final_w_px          = final_px$w,
    final_h_px          = final_px$h,
    max_frames          = if (is.null(max_frames)) NULL else as.integer(max_frames),
    n_workers           = if (is.null(n_workers)) NULL else as.integer(n_workers),
    templates           = templates_resolved,
    couches_temporelles = couches_temporelles
  )

  cfg_path <- write_video_config(cfg, out_dir)

  if (identical(moteur_rendu, "python")) {
    if (is.null(py_bin)) py_bin <- detect_python(python_exe)
    py_script <- file.path(script_dir, "Cartino2D_Etape17_Video_python.py")
    run_python_render(py_bin, py_script, cfg_path)
  } else if (identical(moteur_rendu, "pyqgis")) {
    qgis_runner <- detect_qgis_runner(qgis_dir)
    py_script   <- file.path(script_dir, "Cartino2D_Etape17_Video_pyqgis.py")
    run_pyqgis_render(qgis_runner, py_script, cfg_path)
  } else {
    stop("moteur_rendu inconnu : ", moteur_rendu, " (attendu: 'python' ou 'pyqgis')")
  }

  outputs <- run_ffmpeg_video(ffmpeg_bin, out_dir, names(templates_resolved), fps, fusion_mode)

  message("[Cartino2D Video] Termine. Fichiers generes :")
  print(outputs)
  invisible(outputs)
}

if (sys.nframe() == 0L) {
  executer_etape_video()
}
