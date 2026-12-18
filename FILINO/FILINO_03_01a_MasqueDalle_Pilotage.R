source(file.path(chem_routine,"FILINO_03_01a_MasqueDalle.R"))
source(file.path(chem_routine,"FILINO_03_01a_MasqueEau_Grass.R"),encoding = "utf-8")
source(file.path(chem_routine,"FILINO_03_01a_MasquePont_Grass.R"),encoding = "utf-8")
source(file.path(chem_routine,"FILINO_03_01a_MasqueVege_Grass.R"),encoding = "utf-8")
source(file.path(chem_routine,"FILINO_Utils.R"))

cat("\014")
cat("FILINO_03_01a_MasqueDalle.R\n")

# Lecture de la table d'assemblage
TA=st_read(file.path(dsnlayerTA,nomlayerTA))

# Limitation de la table d'assemblage aux zones à traiter
nb=st_intersects(TA,ZONE)
n_int = which(sapply(nb, length)>0)
if (length(n_int)>0)
{
  cat("##################################################################\n")
  cat("Travail sur la TA:",file.path(dsnlayerTA,nomlayerTA),"\n")
  cat("##################################################################\n")
  
  TA=TA[n_int,]
  
  if (Etap3a[1]==1)
  {
    dimTA1=dim(TA)[1]
    
    nb_proc=min(floor(0.6*detectCores()),nb_proc_Filino_[3],dimTA1)
    if(nb_proc==0)
    {
      
      for (iLAZ in 1:dimTA1)
      {
        # FILINO_03_01a_Job(iLAZ,TA[iLAZ,],dimTA1,NomLaz,reso)
        FILINO_03_01a_Job(iLAZ,TA[iLAZ,],dimTA1,NomLaz,reso,largdalle,paramXYTA,iTA,dsnTALidar,dsnlayer)
      }
    }else{
      
      cat("------ ",nb_proc," CALCULS MODE PARALLELE -------------\n")
      require(foreach)
      cl <- parallel::makeCluster(nb_proc)
      registerDoParallel(cl)
      
      foreach(iLAZ = 1:dimTA1,
              .combine = 'c',
              .inorder = FALSE) %dopar% 
        {
          # =========================================================================
          # 1. ISOLATION TOTALE DE L'ENVIRONNEMENT WINDOWS & GRASS PAR WORKER
          # =========================================================================
          worker_id = paste0("worker_", Sys.getpid())
          worker_env = file.path(SecteurGRASS_, "TEMP_WORKERS", worker_id)
          dir.create(worker_env, recursive = TRUE, showWarnings = FALSE)
          
          # Redirection des dossiers de session propres à ce coeur
          Sys.setenv(APPDATA     = worker_env)
          Sys.setenv(USERPROFILE = worker_env)
          Sys.setenv(TEMP        = worker_env)
          Sys.setenv(TMP         = worker_env)
          Sys.setenv(GISRC       = file.path(worker_env, ".grassrc"))
          
          FILINO_03_01a_Job(iLAZ,TA[iLAZ,],dimTA1,NomLaz,reso,largdalle,paramXYTA,iTA,dsnTALidar,dsnlayer)
        }
      
      stopCluster(cl)
    }
  }
  
  # Fusion de toutes les zones de végétation
  # lecture des zones militaires pour les exclure
  ZICAD=st_transform(
    st_read(nomZICAD),
    st_crs(nEPSG))
  
  if (Etap3a[2]==1)
  {
    setwd(file.path(dsnlayer,NomDirMasqueVEGE,racilayerTA,NomDossDalles))
    FILINO_FusionMasque(NomDirMasqueVEGE,TA,"VegeTropDense","")
  }
  if (Etap3a[3]==1)
  {
    setwd(file.path(dsnlayer,NomDirMasquePONT,racilayerTA,NomDossDalles))
    FILINO_FusionMasque(NomDirMasquePONT,TA,"Empr_PONT","")
  }
  setwd(chem_routine)
}
cat("\n")
cat("\n")
cat("########################################################################################################\n")
cat("######################### FILINO A LIRE SVP ###############################################################\n")
cat("---------------- ETAPE FILINO_03_01a_MasqueDalle_Pilotage.R #######################################\n")
cat("\n")
cat("Vous pouvez ouvrir différents fichiers pour voir la progression mais après pratique, le mieux est de continuer le menu FILINO.\n")
cat("\n")
if (Etap3a[1]==1)
{
  cat("\ Ouvrir :  ",file.path(dsnlayer,NomDirMasqueVIDE,racilayerTA,NomDossDalles),"\n")
  cat("\ et ouvrir des fichiers Masque1.gpkg et Masque2.gpkg pour comprendre le travail.\n")      
}
cat("\n")
if (Etap3a[2]==1)
{
  cat("\ Ouvrir :  ",file.path(dsnlayer,NomDirMasqueVEGE,racilayerTA,NomDossDalles),"\n")
  cat("\ et ouvrir le dernier fichier créé.\n")
}
cat("\n")
if (Etap3a[3]==1)
{
  cat("\ Ouvrir :  ",file.path(dsnlayer,NomDirMasquePONT,racilayerTA,NomDossDalles),"\n")
  cat("\ et ouvrir le dernier fichier créé.\n")
}
cat("\n")
cat("\n")
cat("\ De très nombreux fichiers raster ont été créés dans ",file.path(dsnlayer,NomDirMNTGDAL),"\n")
cat("\ A vous de voir si vous voulez voir le détail de chaque process...\n")
cat("\ mais après les premières utilisations, ce n'est pas pertinent.\n")
cat("\n")

cat("######################### Fin FILINO A LIRE ###############################################################\n")
cat("######################### Ne pas lire les messages d'avis ou warnings en dessous###########################\n")
cat("\n")