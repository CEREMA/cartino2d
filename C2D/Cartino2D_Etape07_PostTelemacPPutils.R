#################################################################################################
################   Etape9_PostTelemacPPutils
#################################################################################################

Etape9_PostTelemacPPutils=function()
{
  # choix = 1 : Python export_res_asc.py (GPU CuPy si dispo, sinon CPU) | choix = 2 : QGIS
  choix <- if (exists("choixPPutilsQgis", inherits = TRUE) && identical(as.integer(get("choixPPutilsQgis", inherits = TRUE)), 0L)) {
    1L
  } else if (exists("has_nvidia_gpu") && has_nvidia_gpu()) {
    1L
  } else {
    2L
  }
  use_py_gpu <- if (exists("is_python_gpu")) is_python_gpu() else (exists("has_nvidia_gpu") && has_nvidia_gpu())
  cat("[Étape 7] Mode export:", ifelse(choix == 1L, ifelse(use_py_gpu, "Python GPU (export_res_asc.py)", "Python CPU (export_res_asc.py --cpu)"), "QGIS (qgis_process)"), "\n")
  listeRES=list.files(dsnlayerC,pattern=".res$")
  
  toremove <- (grepl(pattern = "WD",x =listeRES) & grepl(pattern = ".res",x =listeRES)) | (grepl(pattern = "SFR",x =listeRES) & grepl(pattern = ".res",x =listeRES))
  listeRES <- listeRES[!toremove]
  if (length(listeRES)>0)
  {
    dsnlayerC_ <- file.path(dsnlayerC,"Post")
    dir.create(dsnlayerC_)
    for (ires in 1:length(listeRES))
    {
      # Mettre une conditions pour ne pas refaire si cela a déjà été fait
      # si brut ou final existe...
      ncharsupp=1
      nomres=substr(listeRES[ires],ncharsupp,(nchar(listeRES[ires])-4))
      print(nomres)
      
      checkspatial <- grepl( "spatial",nomres, fixed = TRUE)
      checkshys <- grepl( "shyreg_spat",nomres, fixed = TRUE)
      checkshPB <- grepl( "shyreg_spPB",nomres, fixed = TRUE)
      checkshPN <- grepl( "shyreg_spPN",nomres, fixed = TRUE)
      
      if(checkspatial)
      {
        nomcas_ <- substr(nomres,9,nchar(nomres)) 
        filecas <- file.path(dsnlayerC,paste0(nomcas_,"_s.cas"))
      }else if (checkshys){
        nomcas_ <- substr(nomres,13,nchar(nomres)) 
        filecas <- file.path(dsnlayerC,paste0(nomcas_,"_SHYS.cas"))
      }else if (checkshPB){
        nomcas_ <- substr(nomres,13,nchar(nomres)) 
        filecas <- file.path(dsnlayerC,paste0(nomcas_,"_spPB.cas"))
      }else if (checkshPN){
        nomcas_ <- substr(nomres,13,nchar(nomres)) 
        filecas <- file.path(dsnlayerC,paste0(nomcas_,"_spPN.cas"))
      }else{
        nomcas_ <- substr(nomres,7,nchar(nomres))
        filecas <- file.path(dsnlayerC,paste0(nomcas_,".cas"))
      }
      
      if (file.exists(filecas))
      {
        Lignes=readLines(con=filecas)
        
        RecupTps=rbind("DURATION   ",
                       "GRAPHIC PRINTOUT PERIOD",
                       "TIME STEP ")
        indic1=regexpr(RecupTps[1,1],as.character(Lignes))
        
        Durt_s=as.numeric(substr(Lignes[which(indic1>-1)],38,nchar(Lignes[which(indic1>-1)])))
        indic2=regexpr(RecupTps[2,1],as.character(Lignes))
        
        Past_s=as.numeric(substr(Lignes[which(indic2>-1)],34,nchar(Lignes[which(indic2>-1)])))
        
        indic3=regexpr(RecupTps[3,1],as.character(Lignes))
        Past_Ts=as.numeric(substr(Lignes[which(indic3>-1)],38,nchar(Lignes[which(indic3>-1)])))
        TpsSortie=Durt_s/(Past_s*Past_Ts)
        
        if (is.na(as.numeric(contour$Exzeco))==T)
        {
          cellsize=1
        }else{
          cellsize=as.numeric(contour$Exzeco)/2
          if (dim(Rel_Param_ext)[1]==1 & Rel_Param_ext[1]=="HWT25m_s"){cellsize=contour$Exzeco}
        }
        
        ##### EXPORT RASTER VIA SCRIPTS TELEMAC/CARTINO2D (dans dsnlayerC)
        if (choix==1)
        {
          py_dir <- gsub("/", "\\\\", file.path(chem_routine, "C2D", "scripts_py"))
          scan_out <- file.path(dsnlayerC, "scan_vars.txt")
          py_scan <- paste0(
            "python -c \"from data_manip.extraction.telemac_file import TelemacFile; ",
            "tf=TelemacFile('", listeRES[ires], "'); ",
            "print('  - Number of variables:', len(tf.varnames)); ",
            "[print('            ' + v.ljust(16)) for v in tf.varnames]; ",
            "tf.close()\" > scan_vars.txt"
          )
          run_telemac_py_bat(
            file.path(dsnlayerC, "run_scan_vars.bat"),
            py_scan
          )
          LigneScan <- readLines(con = scan_out)
          idx_nvar <- which(regexpr(pattern = "  - Number of variables:", as.character(LigneScan)) > 0)
          nbreparam <- as.numeric(str_split(LigneScan[idx_nvar], ":")[[1]][2])
          NomParam <- substr(LigneScan[(idx_nvar + 1):(idx_nvar + nbreparam)], 13, 28)

          for (iparam in 1:nbreparam)
          {
            extsortie <- Rel_Param_ext[which(Rel_Param_ext[, 3] == NomParam[iparam]), 1]
            if (length(extsortie) == 0) next
            nomsortieASC <- paste0(dsnlayerC_, "\\", nomres, "_", extsortie, "_Brut.asc")

            # modif en gpkg
            nomsortieASCok <- paste0(dsnlayerC_, "\\", nomres, "_", extsortie, ".gpkg")
            if (file.exists(nomsortieASC) == FALSE)
            {
              if (file.exists(nomsortieASCok) == FALSE)
              {
                print(paste("Résolution Export:", cellsize))
                if (TpsSortie > floor(TpsSortie)) {
                  TpsSortie_ <- as.integer(floor(TpsSortie + 1))
                } else {
                  TpsSortie_ <- as.integer(TpsSortie)
                }

                cmd_asc <- paste0(
                  "python ", shQuote(file.path(py_dir, "export_res_asc.py")),
                  " -i ", listeRES[ires],
                  " -v ", iparam - 1,
                  " -t ", TpsSortie_,
                  " -s ", cellsize,
                  " -o ", shQuote(gsub("/", "\\\\", nomsortieASC)),
                  ifelse(!use_py_gpu, " --cpu", "")
                )
                print(cmd_asc)
                run_telemac_py_bat(file.path(dsnlayerC, "run_export_asc.bat"), cmd_asc)
              } else {
                print(paste0("Déjà présent: ", nomsortieASCok))
              }
            } else {
              print(paste0("Déjà présent: ", nomsortieASC))
            }
          }
        }
        
        #######################################################################
        #######################################################################
        # TELEMAC ET QGIS
        if (choix==2)
        {        
          nomajeter=paste0(nomres,"ajeter.txt")
          nomajeter=paste0("ajeter.txt")
          # Récupération par Telemac
          zzRV=paste0(file.path(dsnlayerC,"RecupVariable.bat"))
          if (exists("build_telemac_env_lines")) {
            writeLines(build_telemac_env_lines(telemac_folder), con = zzRV)
          } else {
            telemac_env_bat_pp <- if (file.exists(file.path(telemac_folder, "env_openTELEMAC.bat"))) {
              paste0("CALL ", gsub("/", "\\\\", telemac_folder), "\\env_openTELEMAC.bat")
            } else {
              paste0("CALL ", gsub("/", "\\\\", telemac_folder), "\\configs\\pysource.bat")
            }
            writeLines(c("chcp 850 >nul", telemac_env_bat_pp), con = zzRV)
          }
          write(""                                                            , file = zzRV, append=T)
          write("SET T2DEXEC=%HOMETEL%\\scripts\\python3\\run_telfile.py"     , file = zzRV, append=T)
          write("SET PATHEXEC=%~dp0"                                          , file = zzRV, append=T)
          write(""                                                            , file = zzRV, append=T)
          write("cd %PATHEXEC%"                                               , file = zzRV, append=T)
          write(""                                                            , file = zzRV, append=T)
          py_scan_aj <- paste0(
            "python -c \"from data_manip.extraction.telemac_file import TelemacFile; ",
            "tf=TelemacFile('", listeRES[ires], "'); ",
            "d=tf.datetime; h=d[3] if 0<=d[3]<=23 else 0; ",
            "print('  - Number of records:', tf.ntimestep); ",
            "print('  - Number of variables:', len(tf.varnames)); ",
            "[print('            ' + v.ljust(16)) for v in tf.varnames]; ",
            "print(f'  - X range : [{tf.meshx.min()}, {tf.meshx.max()}]'); ",
            "print(f'  - Y range : [{tf.meshy.min()}, {tf.meshy.max()}]'); ",
            "print(f'  - Date:   {d[0]:04d}-{d[1]:02d}-{d[2]:02d} {h:02d}:{d[4]:02d}:{d[5]:02d}'); ",
            "print(f'  - Time range: [{tf.times[0]}, {tf.times[-1]}]'); ",
            "tf.close()\" > ", nomajeter
          )
          write(py_scan_aj, file = zzRV, append=T)
          write("exit /b 0"                                                   , file = zzRV, append=T)
          setwd(dsnlayerC)
          toto=system(zzRV)
          
          LignezzRV=readLines(con=file.path(dsnlayerC,nomajeter))
          nici=which(regexpr(pattern=" - Number of records:",as.character(LignezzRV))>0)
          nici=which(regexpr(pattern="  - Number of variables:",as.character(LignezzRV))>0)
          nbreparam=as.numeric(str_split(LignezzRV[nici],":")[[1]][2])
          NomParam=substr(LignezzRV[(nici+1):(nici+nbreparam)],13,28)
          nici=which(regexpr(pattern="- X range ",as.character(LignezzRV))>0)
          xminxmax=substr(LignezzRV[nici],16,nchar(LignezzRV[nici])-1)
          xmin=as.numeric(str_split(xminxmax,",")[[1]][1])
          xmax=as.numeric(str_split(xminxmax,",")[[1]][2])
          nici=which(regexpr(pattern="- Y range ",as.character(LignezzRV))>0)
          yminymax=substr(LignezzRV[nici],16,nchar(LignezzRV[nici])-1)
          ymin=as.numeric(str_split(yminymax,",")[[1]][1])
          ymax=as.numeric(str_split(yminymax,",")[[1]][2])
          
          nici=which(regexpr(pattern="- Date: ",as.character(LignezzRV))>0)
          DateBase=substr(LignezzRV[nici],11,30)
          nici=which(regexpr(pattern="  - Time range: ",as.character(LignezzRV))>0)
          Tempsfinal=as.numeric(str_split(substr(LignezzRV[nici],19,nchar(LignezzRV[nici])-1),",")[[1]][2])
          
          # Convertir la date de base en objet POSIXct
          DateBase_POSIXct <- as.POSIXct(DateBase, format = "%Y-%m-%d %H:%M:%S")
          # Arrondir Tempsfinal à la seconde la plus proche (évite la troncature virgule flottante)
          # et préparer des timestamps candidats (+/- 1s, +/- 2s) si QGIS/MDAL décale d'1 seconde
          temps_candidats <- unique(c(
            round(Tempsfinal),
            round(Tempsfinal) - 1,
            round(Tempsfinal) + 1,
            floor(Tempsfinal),
            ceiling(Tempsfinal),
            round(Tempsfinal) - 2,
            round(Tempsfinal) + 2
          ))
          Dates_candidates <- format(DateBase_POSIXct + temps_candidats, format = "%Y-%m-%dT%H:%M:%SZ")
          DateFinal_formatted <- Dates_candidates[1]
          
          # for (iparam in 1:nbreparam){codeparam=ifelse(iparam==1,0,paste0(codeparam,",",iparam-1))}
          
          xmin_=xmin-cellsize/2
          xmax_=xmax+cellsize/2
          ymin_=ymin-cellsize/2
          ymax_=ymax+cellsize/2
          
          
          decaligroup=0
          for (iparam in 1:nbreparam)
          {
            extsortie=Rel_Param_ext[which(Rel_Param_ext[,3]==NomParam[iparam]),1] #2 pour pputils
            if (NomParam[iparam]=="VELOCITY U      "){decaligroup=-1}
            
            if (length(extsortie)>0)
            {
              nomsortieASCok=paste0(dsnlayerC_,"\\",nomres,"_",extsortie,".gpkg")
              print(nomsortieASCok)
              
              if (file.exists(nomsortieASCok)==FALSE)
              {  
                # =====================================================================
                # OPTIMISATION MULTI-SCÉNARIOS : RÉUTILISATION IMMEDIATE DU BOTTOM
                # =====================================================================
                if (extsortie == "Bottom_m") {
                  nomsortieASC = paste0(dsnlayerC_, "\\", nomres, "_", extsortie, "_Brut.asc")
                  
                  # 1. Vérifier si un GPKG existe déjà dans le dossier Post
                  anciens_gpkg = list.files(dsnlayerC_, pattern = "_Bottom_m\\.gpkg$", full.names = TRUE)
                  anciens_gpkg = anciens_gpkg[anciens_gpkg != nomsortieASCok] # Ne pas se copier soi-même
                  if (length(anciens_gpkg) > 0 && file.exists(anciens_gpkg[1])) {
                    cat("[Étape 7] Bottom_m.gpkg déjà existant pour un autre scénario -> Copie instantanée !\n")
                    file.copy(from = anciens_gpkg[1], to = nomsortieASCok, overwrite = TRUE)
                    next # Saute QGIS meshrasterize
                  }
                  
                  # 2. Sinon, vérifier si un _Brut.asc existe déjà dans le dossier Post
                  anciens_asc = list.files(dsnlayerC_, pattern = "_Bottom_m_Brut\\.asc$", full.names = TRUE)
                  anciens_asc = anciens_asc[anciens_asc != nomsortieASC] # Ne pas se copier soi-même
                  if (length(anciens_asc) > 0 && file.exists(anciens_asc[1])) {
                    cat("[Étape 7] Bottom_m_Brut.asc déjà existant pour un autre scénario -> Copie instantanée !\n")
                    file.copy(from = anciens_asc[1], to = nomsortieASC, overwrite = TRUE)
                    next # Saute QGIS meshrasterize
                  }
                }
                # =====================================================================
                nomsortieBrutTIF=paste0(dsnlayerC_,"\\",nomres,"_",extsortie,"_BrutTIF.tif")
                dates_a_tester <- unique(c(DateFinal_formatted, Dates_candidates))
                rasterize_ok <- FALSE
                for (dt_try in dates_a_tester) {
                  if (file.exists(nomsortieBrutTIF)) unlink(nomsortieBrutTIF)
                  cmd <- paste0(qgis_process, " run native:meshrasterize",
                                " --INPUT=",shQuote(listeRES[ires]),
                                " --EXTENT=",xmin,",",xmax,",",ymin,",",ymax,
                                " --DATASET_GROUPS=",iparam-1+decaligroup,
                                " --DATASET_TIME=",shQuote(dt_try),
                                " --EPSG=",EPSG,
                                " --PIXEL_SIZE=",cellsize,
                                " --OUTPUT=",nomsortieBrutTIF)
                  print(cmd); toto=system(cmd)
                  tif_valide <- file.exists(nomsortieBrutTIF) && isTRUE(file.info(nomsortieBrutTIF)$size > 0)
                  if (tif_valide) {
                    # Vérifier que le raster n'est pas entièrement vide (tout NA si timestamp hors plage)
                    tif_valide <- tryCatch(any(!is.na(raster::values(raster::raster(nomsortieBrutTIF)))), error = function(e) FALSE)
                  }
                  if (tif_valide) {
                    if (dt_try != DateFinal_formatted) {
                      cat("[Étape 7] Timestamp ajusté automatiquement pour QGIS :", dt_try, "(au lieu de", DateFinal_formatted, ")\n")
                      DateFinal_formatted <- dt_try
                    }
                    rasterize_ok <- TRUE
                    break
                  } else {
                    cat("[Étape 7] Échec ou raster vide avec DATASET_TIME =", dt_try, "-> essai suivant...\n")
                  }
                }
                if (!rasterize_ok) {
                  cat("[Étape 7] ERREUR : native:meshrasterize a échoué pour toutes les dates candidates autour de", Tempsfinal, "s\n")
                  next
                }
                
                nomsortieBrutTIF_decalXY=paste0(dsnlayerC_,"\\",nomres,"_",extsortie,"_BrutTIF_decalXY.tif")
                
                cmd <- paste0(qgis_process, " run gdal:warpreproject",
                              " --distance_units=meters --area_units=m2",
                              " --ellipsoid=EPSG:7019",
                              " --INPUT=",shQuote(nomsortieBrutTIF),
                              # " --TARGET_EXTENT_CRS='EPSG:2154'",
                              " --TARGET_EXTENT=",xmin_,",",xmax_,",",ymin_,",",ymax_,
                              " --MULTITHREADING=false",
                              " --EXTRA=",
                              " --OUTPUT=",shQuote(nomsortieBrutTIF_decalXY))
                print(cmd);toto=system(cmd)
                
                unlink(file.path(dirname(nomsortieBrutTIF),list.files(dirname(nomsortieBrutTIF),pattern=basename(nomsortieBrutTIF))))
                
                nomsortieASC=paste0(dsnlayerC_,"\\",nomres,"_",extsortie,"_Brut.asc")
                
                file.rename(nomsortieBrutTIF_decalXY,nomsortieASC)
              }
              else{
                print(paste0('Déjà présent: ',nomsortieASCok))
              }
            }
          }
        }
      }
    }
  }
}


Etape9_fn <- function(){
  tryCatch({          if (ETAPE[9] == 1)
  {
    Etape9_PostTelemacPPutils()
  }}, error = function(e) {skip_to_next <<- TRUE})
  
  if(skip_to_next){
    contours$BUG[nsecteur[ic]] <- "problème étape 9"
    contours$STEP_PRE[nsecteur[ic]] <- -2
  }
}

Etape9_fn_parallel <- function(){
  if (ETAPE[9] == 1)
  {
    Etape9_PostTelemacPPutils()
  }
}

