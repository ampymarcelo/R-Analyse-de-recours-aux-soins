# ==============================================================================
#  RECOURS AUX SOINS — MÈRES D'ENFANTS À MADAGASCAR
#  SCRIPT MAÎTRE
#
#  Structure :
#  ├── MASTER.R
#  ├── config/
#  │   └── 00_config.R            ← chemins, packages, fonctions utilitaires
#  ├── modules/
#  │   ├── 01_preparation.R       ← sélection variables + filtre échantillon
#  │   ├── 02_recodage.R          ← variables catégorielles + score satisfaction
#  │   ├── 03_labels.R            ← factors avec niveaux explicites
#  │   ├── 04_descriptif.R        ← bivariée pondérée + chi²
#  │   ├── 05_multicolinearite.R  ← VIF
#  │   ├── 06_effets_bruts.R      ← mlogit univarié (RRR) par variable
#  │   ├── 07_modeles_pas_a_pas.R ← modèles M0–M6 + tableau + export Excel
#  │   └── 08_hierarchisation.R   ← exclusion successive des déterminants
#  └── output/                    ← fichiers Word/Excel générés
#
#  UTILISATION : exécuter ce fichier uniquement.
#  Pour un module seul : source("config/00_config.R") puis source("modules/0X.R")
# ==============================================================================

# Adapter ce chemin avant toute chose
DIR_PROJECT <- "C:/data_stata/Recours_Soins_R"

source(file.path(DIR_PROJECT, "config/00_config.R"))

source(file.path(DIR_MODULES, "01_preparation.R"))
source(file.path(DIR_MODULES, "02_recodage.R"))
source(file.path(DIR_MODULES, "03_labels.R"))
source(file.path(DIR_MODULES, "04_descriptif.R"))
source(file.path(DIR_MODULES, "05_multicolinearite.R"))
source(file.path(DIR_MODULES, "06_effets_bruts.R"))
source(file.path(DIR_MODULES, "07_modeles_pas_a_pas.R"))
source(file.path(DIR_MODULES, "08_hierarchisation.R"))

message("=== ANALYSE RECOURS AUX SOINS TERMINÉE ===")
