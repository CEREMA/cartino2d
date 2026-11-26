#################################################################################################
################   Etape3_Cli
#################################################################################################

Etape3_Cli=function()
{
  cat("\014")
  cat("ETAPE 3 - Traitement de: ",contour$NOM,"\n")
  NomSlf <- file.path(dsnlayerC,paste0(nom_Telemac,".slf"))
  
  cat(NomSlf,"\n")
  if(file.exists(NomSlf))
  {
    mntgrd <- file.path(dsnlayerC,paste0(nom_maillage,"_",nom_MNT,".grd"))
    
    num <- mntgrd %>% 
      scan(skip = 1,nlines = 1) %>% 
      as.numeric()
    
    # tabMNT <- mntgrd %>% 
    #   scan(sep = " ", skip = 2,nlines = num[2]) %>% 
    #   matrix(nrow = 4,ncol = num[2]) %>% 
    #   t() %>% 
    #   data.frame()
    
    tabMNT <- read.table(file.path(dsnlayerC,paste0(nom_maillage,"_",nom_MNT,".grd")),
                         skip = 2,header = FALSE, nrows = num[2])
    # indice des bords
    indi=read.table(file.path(dsnlayerC,'Cartino2D_pputil.cli'))[,12]
    # plot(tabMNT[indi,2],tabMNT[indi,3])
    
    BUGPOINTS=0
    if (BUGPOINTS==1)
    {
      Res=list()
      for (x in indi)
      {Res[[x]]=st_sf(data.frame(Indi=tabMNT[x,1],Z=tabMNT[x,4]),
                      "geometry" =st_sfc(st_point(c(tabMNT[x,2],tabMNT[x,3])),dim="XY"),crs=EPSG)
      }
      Gagne = do.call(rbind, Res) 
      # st_write(Gagne,file.path(dsnlayerC,"Frontiere.shp"), delete_layer=T, quiet=T)
      st_write(Gagne,file.path(dsnlayerC,"Frontiere.gpkg") , delete_dsn=T, delete_layer=T, quiet=T)
     
    }
    
    Frontiere=st_sf(data.frame(Type="Frontiere",
                               "geometry" =st_sfc(st_linestring(as.matrix(na.omit(tabMNT[indi,2:3])),dim="XY"))))
    # st_write(Frontiere,file.path(dsnlayerC,"Frontiere.shp"), delete_layer=T, quiet=T) #Nabil : pourquoi est ce une ligne ?
    st_write(Frontiere,file.path(dsnlayerC,"Frontiere.gpkg"), delete_dsn=T, delete_layer=T, quiet=T)
    
    # Modification conditions limites
    nomclipputil=paste0(dsnlayerC,"\\",nom_Telemac,"_pputil.cli")
    cat(nomclipputil,"\n")
    if(file.exists(nomclipputil)) 
    {
      tab1=read.table(nomclipputil,header=F,sep=" ")
      
      nomcli=paste0(dsnlayerC,"\\",nom_Telemac,".cli")
      # faire 2 sortes de conditions limites
      # Aval max de 0.5 et des COTE_AVAL+qqch comme 0.5 ou 1m
      # reste frontières fermées
      NomUnivar=file.path(dsnlayerC,"univar.txt")
      
      COTE_AVAL=max(contour$COTEAVALM,
                    contour$COTEAVALAJ+as.numeric(scan(file=NomUnivar,NomUnivar,sep=":",skip=6,nlines=1,dec="."))[2],
                    -contour$DecAltiMNT+contour$COTEAVALAJ+min(tabMNT[indi,4]))
      
      nbLiq=data.frame(which(tabMNT[indi,4]<COTE_AVAL))
      cat(dim(nbLiq)[1]," ")
      # tambouille pour ajouter le point avant et après chaque point retenu
      # Sans cela bug si on n'a qu'un seul point bas sur une frontière, point et pas éléments
      
      if (min(nbLiq)==0){
        nbLiq=rbind(nbLiq,nbLiq[dim(nbLiq)[1],1])
        cat(dim(nbLiq)[1]," ")
      }
      if (max(nbLiq)==dim(nbLiq)[1]){
        nbLiq=rbind(1,nbLiq)
        nbLiq=unique(nbLiq)
        cat(dim(nbLiq)[1]," ")
      }
      nbLiq=unique(rbind(nbLiq,nbLiq+1,nbLiq-1))
      nbLiq=unique(nbLiq)
      cat(dim(nbLiq)[1]," ")
      
      nbLiq=nbLiq[order(nbLiq[,1]),]
      cat(dim(nbLiq)[1]," ")
      
      nbtrop=which((nbLiq<0))
      if (length(nbtrop)>0){
        print(nbtrop)
        nbLiq=nbLiq[-1,]
        cat(dim(nbLiq)[1]," ")
      }
      
      nbtrop=which(nbLiq[length(nbLiq)]>dim(indi)[1])
      if (length(nbtrop)>0){
        print(nbtrop)
        nbLiq=nbLiq[-(length(nbLiq))]
        cat(dim(nbLiq)[1]," ")
      }
      
      # Tambouille pour vérifier qu'il n'y a pas 1 seul point SOLIDE entre 2 points non solides
      # ca ne devrait pas marcher si cela arrive sur le 1er ou dernier point mais on aurait pas de chance...
      solo=which(sapply(1:(length(nbLiq)-1), 
                        function(x) {nbLiq[x+1]-nbLiq[x]})==2)
      
      if (length(solo)>0){
        nbLiq=rbind(as.matrix(nbLiq[1:solo]),nbLiq[solo]+1,as.matrix(nbLiq[(solo+1):length(nbLiq)]))
        cat(dim(nbLiq)[1]," ")
      }
      
      # Mais parfois on n'a pas de chance, gestion 1er et dernier point
      # 1er point
      if (nbLiq[1]==2 & nbLiq[length(nbLiq)]==dim(tab1)[1])
      {
        nbLiq=rbind(1,as.matrix(nbLiq))
        nbLiq=unique(nbLiq)
        cat(dim(nbLiq)[1]," ")
      }
      # dernier point
      if (nbLiq[1]==1 & nbLiq[length(nbLiq)]==(dim(tab1)[1]-1))
      {
        nbLiq=rbind(as.matrix(nbLiq),dim(tab1)[1])
        nbLiq=unique(nbLiq)
        cat(dim(nbLiq)[1]," ")
      }
      
      nici=which(nbLiq>length(indi) | nbLiq==0)
      if (length(nici)>0){nbLiq=nbLiq[-nici]}
      cat(dim(nbLiq)[1]," ")
      
      tab1[nbLiq,1]=5
      tab1[nbLiq,2]=4
      tab1[nbLiq,3]=4
      
      ########################################################################################################"
      # Il reste parfois un  2 2 2 au milieu 5 4 4 ...
      # Cas général
      bug20220301=which(sapply(2:(dim(tab1)[1]-1), function(x) {tab1[x-1,1]==5 & tab1[x+1,1]==5 & tab1[x,1]==2})==T)
      if(length(bug20220301)>0) 
      {
        tab1[bug20220301+1,1]=5
        tab1[bug20220301+1,2]=4
        tab1[bug20220301+1,3]=4
      }
      
      # Cas 1er ou dernier
      if (tab1[dim(tab1)[1],1]==5 & tab1[2,1]==5 & tab1[1,1]==2) {tab1[1,1:3]=c(5,4,4)}
      if (tab1[1,1]==5 & tab1[dim(tab1)[1]-1,1]==5 & tab1[dim(tab1)[1],1]==2) {tab1[dim(tab1)[1],1:3]=c(5,4,4)}
      
      
      # lines(tabMNT[indi[nbLiq],2],tabMNT[indi[nbLiq],3],'type'='p',col='red')
      write.table(tab1, file=nomcli, row.names=FALSE, col.names=FALSE, sep=" ")
      
      #######################################################################################################
      # Création de la couche des frontières ouvertes pour une possible ré-utilisation
      nsaut=unique(c(0,which(nbLiq[-1]-nbLiq[-length(nbLiq)]>1),length(nbLiq)))
      Sortie_l=lapply(1:(length(nsaut)-1), function(x) {
        st_sf(data.frame(Type="FrontiereSortie",
                         "geometry" =st_sfc(st_linestring(as.matrix(tabMNT[indi[nbLiq[(nsaut[x]+1):nsaut[x+1]]],2:3]),dim="XY"),crs=EPSG)
        ))})
      
      Sortie=do.call(rbind,Sortie_l)
      Sortie$LIHBOR=NA_integer_
      Sortie$LIHBOR = 5
      Sortie$LIUBOR_LIVBOR = 4
      Sortie$LITBOR = 4
      Sortie$Z=as.character(COTE_AVAL)
      Sortie$Manuel=NA_integer_;Sortie$Manuel=0
      Sortie$NOM=contour$NOM
      
      # st_write(Sortie,file.path(dsnlayerC,"FrontiereSortie.shp"), delete_layer=T, quiet=T)
      st_write(Sortie,file.path(dsnlayerC,"FrontiereSortie.gpkg"), delete_dsn=T,delete_layer=T, quiet=T)
      # Ancienne méthode
      # Sortie=st_sf(data.frame(Type="FrontiereSortie",
      #                         "geometry" =st_sfc(st_linestring(as.matrix(tabMNT[indi[nbLiq],2:3]),dim="XY"))))
      nomCL_Manuel=file.path(dsnlayerC,"FrontiereSortie_Manuel.gpkg")
      # Export du fichier Manuel
      if (file.exists(nomCL_Manuel)==F)
      {
        st_write(st_buffer(Sortie,1),nomCL_Manuel, driver = "GPKG", delete_dsn = TRUE, quiet = TRUE)
      }
      
      if (file.exists(nomCL_Manuel)==T)
      {
        # lecture du fichier
        CL=st_read(nomCL_Manuel)
        
        # gestion de la submersion marine
        # contour$SubMar= "H:/Cartino2D_SM/France/_SubMarine/SubMarPACA/BUFFER/C2DMer25_buffer.gpkg"
        if (!is.null(contour$SubMar) && isTRUE(nchar(trimws(contour$SubMar)) > 0))
        {
          # Ajout de la submersion marine
          nomBufMer="H:/FILINO_Travail/00_SIGBase/DEPARTEMENT_Buf_pour_mer.shp"
          MerCL=st_read(nomBufMer)
          
          CL=st_difference(CL,MerCL)
          CL$Manuel=1
          CL$Z=1:nrow(CL)
          st_write(CL,nomCL_Manuel, driver = "GPKG", delete_dsn = TRUE, quiet = TRUE)
          # Faire un nouveau Liq
        }
        

        #S'il y a un changement
        if (max(CL$Manuel)>0)
        {
          plot(tabMNT[tab1[,12],2:3])
          PtsCL <- st_cast(st_sfc(st_multipoint(x = as.matrix(tabMNT[tab1[,12],2:3]), dim = "XY")), "POINT")
          st_crs(PtsCL) <- EPSG
          tab2=tab1
          
          tab2[,1:3]=c(2,2,2)
          tab2$CL=NA
          
          for (icl in 1:nrow(CL))
          {
            nb=st_intersects(PtsCL,CL[icl,])
            n_int = which(sapply(nb, length)>0)
            
            plot(PtsCL[n_int,])
            
            tab2[n_int,1]=CL$LIHBOR[icl]
            tab2[n_int,2]=CL$LIUBOR_LIVBOR[icl]
            tab2[n_int,3]=CL$LITBOR[icl]
            tab2$CL[n_int]=CL$Z[icl]
            
          }
          # Numéro des CL libre
          nCLlibre=which(!is.na(tab2$CL))
          
          SautCL=c(1,which(tab2$CL[nCLlibre[-1]]!=tab2$CL[nCLlibre[-length(nCLlibre)]]),length(nCLlibre))
          
          tabliq=c(0,3600,9999999)
          entete="T"
          for (InChang in 2:(length(SautCL)))
          {
            tabliq=cbind(tabliq,c(min(tab2$CL[nCLlibre[SautCL]],COTE_AVAL),tab2$CL[nCLlibre[SautCL[InChang]]],tab2$CL[nCLlibre[SautCL[InChang]]]))
            entete=paste0(entete," SL(",InChang-1,")")
          }
          nomCLliq=file.path(dsnlayerC,"CL.liq")
          write("# Fichier des frontières liquides transitoires", file = nomCLliq)
          write(paste0("# Généré le ",format(Sys.time(),format="%Y%m%d_%H%M%S")," par Cartino2D"), file = nomCLliq, append=T)
          write(entete, file = nomCLliq, append=T)
          write("s m", file = nomCLliq, append=T)
          write(t(as.matrix(tabliq)), file = nomCLliq, ncolumns = length(SautCL), append=T)
          
          
          # PRESCRIBED ELEVATIONS        =1;-9
          # LIQUID BOUNDARIES FILE = CL.liq
          # OPTION FOR LIQUID BOUNDARIES =1;1
          # MAXIMUM NUMBER OF BOUNDARIES=800
          # lines(tabMNT[indi[nbLiq],2],tabMNT[indi[nbLiq],3],'type'='p',col='red')
          write.table(tab2, file=nomcli, row.names=FALSE, col.names=FALSE, sep=" ")
        }

      }
    }else{
      cat("FICHIER ",nomclipputil, " INTROUVABLE\n")
      write.table(0, file=paste0(nomclipputil,"BUGGG"), row.names=FALSE, col.names=FALSE, sep=" ")
    }
  }else{
    cat("FICHIER ",NomSlf, " INTROUVABLE\n")
    write.table(0, file=paste0(NomSlf,"BUGGG"), row.names=FALSE, col.names=FALSE, sep=" ")
  }
  ### gestion des sections de contrôle
  
  Gestion_Sections_Controle(dsnlayer, dsnlayerC, contour, 0)
}


Etape3_fn <- function(){
  tryCatch({      if (ETAPE[3] == 1){
    
    
    Etape3_Cli()
    
  }}, error = function(e) { skip_to_next <<- TRUE})
  
  return(skip_to_next)
}

Etape3_fn_parallel <- function(){
  if (ETAPE[3] == 1){
    
    
    Etape3_Cli()
    
  }
}
