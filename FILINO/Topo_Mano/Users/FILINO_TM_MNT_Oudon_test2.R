# ATTENTION AUX / et pas //
# Multi-Polygones avec le champ "NBief" et si besoin "NOM"
nomBief=""
# MutliPoints3D
nomPts3D=""
# Multi-Polygones avec possibilité du champ "NBief" et "DistBuf"
nomTampon="" #"C:/Users/louise.lebrun/Documents/Mascaret_Oudon/points_bathy_Tampon.gpkg"
# Nom Mini-semi-Points (ex:Bathy hydromètres Aude)
nomSemiPts3D="" #""
# Mutli-Lignes3D avec les champs "Type"     "NBief"    "ZsiTYpe1" "NSection"
# nomLignes3D=""
nomLignes3D="C:/Users/louise.lebrun/Documents/Travail_Filino_Oudon/test_2/topo_profil_BV_etude_Z_Ligne_3D_Ord_Sens_pont_dalle.gpkg"
##### Nom du fichier de rives/ligne de contrainte
##### Structure à définir
nomRives="" #"C:/Users/louise.lebrun/Documents/Travail_Filino_Oudon/rives.gpkg"
# Table d'assemblage du Lidar sur lequel sera pris la donné MNT (si Type =0)
nomTA_LidarBase="C:/Cartino2D/Craon/_MNT2/TA_TIN_Direct.shp" #"C:\\Cartino2D_Github\\Craon\\_MNT\\TA_MNT_LDH_Craon.gpkg"
# Table d'assemblage utilisée pour modifier le MNT
### DANGEREUX si mêmes données que précédement
nomTA_LidarC2D="C:/Cartino2D/Craon/_MNT2/TA_TIN_lit_mineur.gpkg"#"C:\\Cartino2D_Github\\Craon\\_MNT2\\TA_MNT_LDH_Craon.gpkg" 
# Racine des dalles MNT
raci_exp="TA_TIN"#
# Système de projection
EPSG=2154
# Buffer pour le tampon si non integré dans un champ "DistBuf" de nomTampon
DistBuf=50
# Buffer pour le tampon des Semi Points3D
DistBufSemPts3D=50
AireInterieurMin=1000
# valeur de début du NBief si non integré dans un champ "nomBief" de nomTampon
NBief=1 # si non integré dans champ nom Bief, permet de mettre un n° si on traite plusieurs jeux de données
# Nom du secteur GRASS
SecteurGRASS_="C:/GRASSDATA/PontRivCanaux/PRC"
# Resolution
reso=0.5