# ==============================================================================
# Cartino2D - Etape 18 : Export & Dashboard HTML interactif (Leaflet)
# ==============================================================================
# Genere un dashboard HTML interactif géoreference (HSF & HWH synchronises) :
# - Couches rasters legeres en PNG indexes 8-bit (1 indice entier par classe QML)
# - Resolution basee sur MNTFinal.gpkg (plancher >= 1.0 m)
# - Zoom / deplacement libres sur fonds IGN Ortho / Plan IGN / OSM
# - Curseur temporel, Play/Pause, selecteur de vitesse, opacite, points cliquables
# ==============================================================================

# ------------------------------------------------------------------------------
# PARAMETRES UTILISATEUR (A ADAPTER AVANT EXECUTION)
# ------------------------------------------------------------------------------

res_file <- "D:/Cartino2D/MonCalcul/r2d_resultat.res"
out_dir  <- "D:/Cartino2D/MonCalcul/dashboard_out"

# Contour zone de calcul valide (NULL = recherche auto Step_Cartino2d_2_Valid_Calcul)
valid_zone_file <- NULL

# Ouvrages hydrauliques (anti-trous Etape 8 : max(FREE SURFACE - Bottom_clean, 0))
ouv_hydrau_file   <- NULL
ouv_hydrau_buf_m  <- 15
bottom_clean_file <- NULL
mnt_nat_file      <- NULL  # NULL = recherche auto de MNT.vrt / *_MNT.vrt (sans trous OH)
mnt_final_file    <- NULL  # NULL = recherche auto de MNTFinal.gpkg (resolution >= 1 m uniquement)

# Hyetogramme interactif (brut + net) :
show_runoff_inset <- TRUE
runoff_var        <- "ACC RUNOFF"
pluie_file        <- NULL  # NULL = recherche auto <res>.txt

# Logo & projection
logo_file <- "C2D/_Cartino2D_Qml_et_autre/VIDEOS/Logo RF Cerema horizontal.jpg"
crs_epsg  <- 2154L

# Allegement prealable via run_telfile alter
# Note : inclut FREE SURFACE et BOTTOM pour le traitement anti-trous OH (HWH & HSF).
# Mettre do_alter <- FALSE (ou ajouter "ACC RUNOFF" a alter_vars) pour afficher ACC RUNOFF / RUNOFF.
do_alter   <- TRUE
alter_vars <- c("WATER DEPTH", "SCALAR FLOWRATE", "FREE SURFACE", "BOTTOM")

# Mode de rendu des couches HSF / HWH :
# - "png"   : rasters PNG 8-bit indexes (tres leger, resolution MNTFinal >= 1 m)
# - "webgl" : rendu GPU direct des triangles du maillage (nettete infinie au zoom, type Crayfish)
mode_rendu <- "png"

# Format du livrable :
# - TRUE  : un seul fichier dashboard.html autonome (images embarquees en base64)
# - FALSE : dashboard.html leger + dashboard_data.js + dossier overlays/
standalone_html <- TRUE

# Origine temporelle (NULL = lecture auto dans l'en-tete Serafin)
t0_override <- NULL

# Titre (1 a 3 lignes separees par \n)
titre_evt <- "Evenement: 19-20 Octobre 2026\nCommune: Port-de-Bouc\nSecteur: Cartino2D"

# Templates cartes synchronisees
templates <- list(
  HSF = list(
    dataset = "SCALAR FLOWRATE",
    qml     = "C2D/_Cartino2D_Qml_et_autre/HSF_m2_s.qml"
  ),
  HWH = list(
    dataset = "WATER DEPTH",
    qml     = "C2D/_Cartino2D_Qml_et_autre/HWH_m.qml"
  )
)

# Parametres dashboard
fps_defaut <- 5L    # Vitesse 1x par defaut dans le lecteur
max_frames <- NULL  # NULL = tous les pas de temps ; entier (ex: 10L) pour test rapide
n_workers  <- NULL  # NULL = auto (min(coeurs - 1, 6)), 1L = sequentiel

# Couches vectorielles temporelles (points cliquables sur la carte)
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
    if (nzchar(doc_path) && file.exists(file.path(dirname(doc_path), "Cartino2D_Etape18_Dashboard_python.py"))) {
      return(dirname(normalizePath(doc_path, winslash = "/")))
    }
  }
  if (exists("chem_routine", inherits = TRUE)) {
    cand <- file.path(get("chem_routine", inherits = TRUE), "C2D")
    if (file.exists(file.path(cand, "Cartino2D_Etape18_Dashboard_python.py"))) {
      return(normalizePath(cand, winslash = "/"))
    }
  }
  if (file.exists("C2D/Cartino2D_Etape18_Dashboard_python.py")) {
    return(normalizePath("C2D", winslash = "/"))
  }
  if (file.exists("Cartino2D_Etape18_Dashboard_python.py")) {
    return(normalizePath(".", winslash = "/"))
  }
  normalizePath(".", winslash = "/")
}

.c2d_dash_script_dir <- detect_current_script_dir()

get_script_dir <- function() {
  if (exists(".c2d_dash_script_dir", inherits = TRUE) &&
      file.exists(file.path(.c2d_dash_script_dir, "Cartino2D_Etape18_Dashboard_python.py"))) {
    return(.c2d_dash_script_dir)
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
  message("[Cartino2D Dashboard] ", label, " : ", cmd)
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

write_dashboard_config <- function(cfg_list, out_dir_path) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Le package R 'jsonlite' est requis (install.packages('jsonlite')).")
  }
  cfg_path <- file.path(out_dir_path, "config_dashboard.json")
  jsonlite::write_json(cfg_list, path = cfg_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
  normalizePath(cfg_path, winslash = "/")
}

run_python_dashboard <- function(py_bin, py_script, cfg_path) {
  if (!file.exists(py_script)) {
    stop("Script Python dashboard introuvable : ", py_script)
  }
  cmd <- sprintf('"%s" "%s" "%s"', py_bin, py_script, cfg_path)
  run_system_checked(cmd, "Generation overlays & dashboard HTML")
}

# ------------------------------------------------------------------------------
# EXECUTION PRINCIPALE
# ------------------------------------------------------------------------------

executer_etape_dashboard <- function() {
  if (!file.exists(res_file)) {
    stop("Fichier .res introuvable : ", res_file)
  }
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE)
  }

  script_dir  <- get_script_dir()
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
  pluie_path <- detect_nearby_vector(
    pluie_file, res_file,
    c(rain_txt_name),
    "pluie_file"
  )

  py_bin <- detect_python(python_exe)
  logo_resolved <- resolve_resource_path(logo_file, script_dir)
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

  cfg <- list(
    res_file            = normalizePath(res_to_render, winslash = "/"),
    out_dir             = normalizePath(out_dir, winslash = "/"),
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
    crs_epsg            = as.integer(crs_epsg),
    t0_override         = t0_override,
    titre_evt           = titre_evt,
    fps_defaut          = as.integer(fps_defaut),
    mode_rendu          = mode_rendu,
    standalone_html     = isTRUE(standalone_html),
    max_frames          = if (is.null(max_frames)) NULL else as.integer(max_frames),
    n_workers           = if (is.null(n_workers)) NULL else as.integer(n_workers),
    templates           = templates_resolved,
    couches_temporelles = couches_temporelles
  )

  cfg_path <- write_dashboard_config(cfg, out_dir)
  py_script <- file.path(script_dir, "Cartino2D_Etape18_Dashboard_python.py")
  run_python_dashboard(py_bin, py_script, cfg_path)

  dash_html <- file.path(out_dir, "dashboard.html")
  message("[Cartino2D Dashboard] Termine : ", normalizePath(dash_html, winslash = "/", mustWork = FALSE))
  invisible(dash_html)
}

if (sys.nframe() == 0L) {
  executer_etape_dashboard()
}
