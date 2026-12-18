source(file.path(chem_routine,"FILINO_19_14_Herbe.R"))
nb_proc=min(floor(0.6*detectCores()),nb_proc_Filino_[19],dim(ZONE)[1])
if(nb_proc==0)
{
  for (iZone in 1:dim(ZONE)[1])
  {
    FILINO_19_14_Herbe_Job(iZone,ZONE)
  }
}else{
  cat("------ ",nb_proc," CALCULS MODE PARALLELE -------------\n")
  require(foreach)
  cl <- parallel::makeCluster(nb_proc)
  registerDoParallel(cl)
  foreach(iZone = 1:dim(ZONE)[1],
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
      
      FILINO_19_14_Herbe_Job(iZone,ZONE)
    }
  
  stopCluster(cl)
}

