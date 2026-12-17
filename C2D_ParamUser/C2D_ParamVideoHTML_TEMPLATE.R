# ====================================================================================================================
# CARTINO2D - PARAMETRES VIDEO & DASHBOARD HTML (Etapes 14 & 15 dans C2D_RUN.R)
# ====================================================================================================================
# Instructions :
# 1. Copier ce fichier sous "C2D_ParamUser/C2D_ParamVideoHTML.R" (ou "C2D_ParamVideoHTML_MonProjet.R").
#    Si plusieurs fichiers C2D_ParamVideoHTML*.R existent dans C2D_ParamUser/, un menu vous permettra
#    de choisir celui a utiliser.
# 2. Adapter uniquement les parametres souhaites ci-dessous.
#    Tous les chemins d'assets fixes (.qml, .qpt, logo Cerema) et d'outils (Python, TELEMAC, QGIS, ffmpeg)
#    sont resolus automatiquement depuis C2D/_Cartino2D_Qml_et_autre/ et C2D_LienOutilsPC.R lorsqu'ils
#    valent NULL.
# ====================================================================================================================

# --------------------------------------------------------------------------------------------------------------------
# 1. TITRE & ORIGINE TEMPORELLE
# --------------------------------------------------------------------------------------------------------------------
# Titre affiche dans le bandeau haut (jusqu'a 3 lignes separees par "\n").
# NULL = generation automatique :
#   "Evenement: <nom du scenario>\nSecteur: <NOM>\nZone: <NOMPOST>"
# Placeholders supportes si vous fournissez une chaine : {SECTEUR}, {NOMPOST}, {SCENARIO}
VH_titre_evt <- NULL

# Origine temporelle : NULL = lecture automatique dans l'en-tete du .res,
# sinon chaine "YYYY-MM-DD HH:MM:SS"
VH_t0_override <- NULL

# --------------------------------------------------------------------------------------------------------------------
# 2. OUVRAGES HYDRAULIQUES, ZONE VALIDE & PLUIE / RUNOFF
# --------------------------------------------------------------------------------------------------------------------
# Rayon tampon (m) autour des entrees/sorties d'ouvrages pour le rebouchage anti-trous (HWH et HSF)
VH_ouv_hydrau_buf_m <- 15

# Afficher les encarts pluie / ruissellement (ACC RUNOFF, RUNOFF, pluie brute, hyetogramme)
VH_show_runoff_inset <- TRUE
VH_runoff_var        <- "ACC RUNOFF"

# Fichiers optionnels (NULL = recherche automatique dans le dossier du secteur / du .res et dsnPluie)
VH_pluie_file        <- NULL  # <scenario>.txt (pluie spatialisee)
VH_valid_zone_file   <- NULL  # Step_Cartino2d_2_Valid_Calcul.gpkg/.shp
VH_ouv_hydrau_file   <- NULL  # OuvHydrau_PtDebFin.gpkg/.shp
VH_bottom_clean_file <- NULL  # *_Bottom_m.gpkg/.tif
VH_mnt_nat_file      <- NULL  # MNT.vrt / *_MNT.vrt (sans creusement OH)
VH_mnt_final_file    <- NULL  # MNTFinal.gpkg/.tif (sert uniquement a fixer la resolution raster >= 1 m)

# --------------------------------------------------------------------------------------------------------------------
# 3. COUCHES VECTORIELLES TEMPORELLES (ex. interventions pompiers, laisses horodatees...)
# --------------------------------------------------------------------------------------------------------------------
# Liste de 0 a N couches ponctuelles/vectorielles horodatees :
# - nom         : libelle dans la legende
# - path        : chemin vers le .shp / .gpkg
# - col_date    : colonne date (ou date+heure si col_heure = NULL)
# - col_heure   : colonne heure separee (ou NULL si une seule colonne)
# - format_dt   : NULL = detection auto, sinon format strptime (ex. "%d/%m/%Y %H:%M:%S")
# - mode        : "rouge_puis_vert", "cumulatif", ou "fenetre"
# - fenetre_min : duree en minutes pendant laquelle le point reste rouge avant de passer au vert
# - qml         : chemin vers style QGIS optionnel (NULL = style par defaut)
VH_couches_temporelles <- list(
  # list(
  #   nom         = "Interventions (pompiers)",
  #   path        = "D:/Chemin/vers/bd_eau_13.shp",
  #   col_date    = "date",
  #   col_heure   = "heure",
  #   format_dt   = NULL,
  #   mode        = "rouge_puis_vert",
  #   fenetre_min = 30,
  #   qml         = NULL
  # )
)

# --------------------------------------------------------------------------------------------------------------------
# 4. ALLEGEMENT PREALABLE DU .RES (run_telfile.py alter)
# --------------------------------------------------------------------------------------------------------------------
# Note : inclure "FREE SURFACE" et "BOTTOM" est necessaire pour le traitement anti-trous OH sur HWH et HSF.
VH_do_alter_video   <- TRUE
VH_alter_vars_video <- c("WATER DEPTH", "SCALAR FLOWRATE", "FREE SURFACE", "BOTTOM", "ACC RUNOFF")

VH_do_alter_html    <- TRUE
VH_alter_vars_html  <- c("WATER DEPTH", "SCALAR FLOWRATE", "FREE SURFACE", "BOTTOM", "ACC RUNOFF")

# --------------------------------------------------------------------------------------------------------------------
# 5. PARAMETRES VIDEO (Etape 14 du menu C2D_RUN.R / Etape 17)
# --------------------------------------------------------------------------------------------------------------------
VH_moteur_rendu       <- "python"     # "python" (rapide, matplotlib+numpy) ou "pyqgis" (templates .qpt QGIS)
VH_format_video       <- "ppt_16_9"   # "ppt_16_9" (1920x1080), "ppt_4_3" (1440x1080), ou "auto"
VH_fusion_mode        <- "hstack"     # "hstack", "vstack", "concat", ou "none"
VH_fps                <- 5L
VH_dpi                <- 150L
VH_basemap_source     <- "auto"       # "auto" (IGN Ortho -> Plan IGN -> OSM -> hillshade), "ign_ortho", "ign_plan", "osm", "hillshade", "none"
VH_fond_carte_file    <- NULL         # Raster local (GeoTIFF/VRT) prioritaire si renseigne
VH_basemap_blur       <- 2L           # Rayon de flou en pixels (0 = net)
VH_basemap_alpha      <- 0.55         # Opacite du fond de carte (0..1)
VH_hillshade_z_factor <- 3.5          # Exageration verticale du hillshade MNT (0 = desactive)
VH_sous_dossier_video <- "Videos"     # Sous-dossier cree dans le repertoire du secteur

# --------------------------------------------------------------------------------------------------------------------
# 6. PARAMETRES DASHBOARD HTML (Etape 15 du menu C2D_RUN.R / Etape 18)
# --------------------------------------------------------------------------------------------------------------------
VH_mode_rendu_html   <- "webgl"            # "webgl" (maillage GPU, zoom net) ou "png" (rasters indexes 8-bit)
VH_standalone_html   <- TRUE               # TRUE = 1 fichier dashboard.html autonome ; FALSE = leger + overlays/
VH_fps_defaut_html   <- 5L                 # Vitesse 1x par defaut dans le lecteur
VH_sous_dossier_html <- "Dashboards_HTML"  # Sous-dossier cree dans le repertoire du secteur

# Radar externe & Pluviometres (Lot 2 Etape 18 - emprise elargie autour du BV)
VH_radar_ext_path  <- NULL             # Dossier de rasters horodates (*.grb, *.tif, *.asc, *.grd), GeoTIFF multi-bandes, ou .txt ANTILOPE
VH_radar_buffer_km <- 50               # Tampon (km) autour du BV pour suivre l'arrivee des cellules pluvieuses
VH_radar_palette   <- "intensite_mmh"  # "intensite_mmh", "cumul_5min", ou "cumul_1h"
VH_pluvios_sources <- list(
  # list(path = "D:/Pluvios/MF_6min_dept13.csv.gz", source = "MF", tz = "UTC"),
  # list(path = "D:/Pluvios/EDF_stations.csv", source = "EDF", tz = "Europe/Paris"),
  # list(path = "D:/Pluvios/Netatmo_export.json", source = "Netatmo", tz = "UTC")
)
VH_auto_download_mf_6min <- TRUE  # Telecharge auto les CSV.GZ Meteo-France 6 min (data.gouv.fr, sans cle)
VH_meteo_cache_dir       <- NULL  # Cache local (NULL = <dossier secteur>/_Cache_Meteo)
VH_infoclimat_api_key    <- NULL  # Cle API Infoclimat Open Data (optionnelle, pour stations StatIC)

# --------------------------------------------------------------------------------------------------------------------
# 7. PERFORMANCE & EXECUTION
# --------------------------------------------------------------------------------------------------------------------
VH_max_frames <- NULL  # NULL = tous les pas de temps ; entier (ex. 10L) pour test rapide
VH_n_workers  <- NULL  # NULL = auto (min(coeurs - 1, 6)) ; 1L = sequentiel

# --------------------------------------------------------------------------------------------------------------------
# 8. ASSETS FIXES & OUTILS EXTERNES (NULL = detection automatique via C2D/_Cartino2D_Qml_et_autre & C2D_LienOutilsPC)
# --------------------------------------------------------------------------------------------------------------------
VH_logo_file       <- NULL  # Logo principal (ou vecteur de chemins) ; NULL = Logo RF Cerema par defaut
VH_logos_extra     <- character(0)  # Logos partenaires en plus (ex. c("D:/Logos/Logo1.png", "D:/Logos/Logo2.png"))
VH_templates       <- NULL  # Defaut : HSF (HSF_m2_s.qml + Spatial_HSF.qpt) et HWH (HWH_m.qml + Spatial_HWH.qpt)
VH_python_exe      <- NULL
VH_qgis_dir        <- NULL
VH_ffmpeg_exe      <- NULL
VH_run_telfile_cmd <- NULL
VH_telemac_env_bat <- NULL
