# ==============================================================================
#  00_CONFIG.R — Paramètres globaux de l'analyse Recours aux soins
#  Seul fichier à modifier selon la machine et le contexte
#
#  Équivalences Stata → R :
#    global / macro   →  variable R (chaîne de caractères)
#    asdoc            →  officer (Word) + openxlsx (Excel)
#    svyset           →  survey::svydesign()
#    mlogit           →  nnet::multinom()
#    estat vif        →  car::vif()
#    esttab           →  modelsummary::modelsummary()
# ==============================================================================

# ==============================================================================
# 1. PACKAGES REQUIS
# ==============================================================================
pkgs <- c(
  "haven",          # lire les fichiers .dta Stata
  "dplyr",          # manipulation de données
  "tidyr",          # reshape
  "forcats",        # gestion des factors (équiv. label values)
  "survey",         # analyses pondérées (équiv. svyset)
  "nnet",           # régression logistique multinomiale (mlogit)
  "car",            # VIF (équiv. estat vif)
  "pROC",           # courbe ROC (équiv. lroc)
  "modelsummary",   # tableau comparatif de modèles (équiv. esttab)
  "officer",        # export Word .docx (équiv. asdoc)
  "openxlsx",       # export Excel .xlsx (équiv. putexcel)
  "flextable",      # tableaux formatés dans Word
  "broom",          # tidy() pour extraire les résultats de modèles
  "scales",         # formatage des nombres
  "knitr"           # affichage console propre
)

# Installation automatique des packages manquants
install_if_missing <- function(p) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
invisible(lapply(pkgs, install_if_missing))
invisible(lapply(pkgs, library, character.only = TRUE))

# ==============================================================================
# 2. CHEMINS — modifier uniquement DIR_PROJECT
# ==============================================================================
DIR_PROJECT <- "C:/data_stata/Recours_Soins_R"
DIR_DATA    <- file.path(DIR_PROJECT, "data")
DIR_OUTPUT  <- file.path(DIR_PROJECT, "output")
DIR_MODULES <- file.path(DIR_PROJECT, "modules")

dir.create(DIR_OUTPUT, showWarnings = FALSE, recursive = TRUE)

# ==============================================================================
# 3. VARIABLES CLÉS
# ==============================================================================
BASE_SOURCE <- "BaseCible_RecoursSoins.dta"
DEP_VAR     <- "Type_Recours"
POIDS       <- "HHWEIGHT"

# Variables explicatives (liste utilisée dans plusieurs modules)
VARS_EXPLIC <- c("AgeFEm2X", "SituaMatr", "NivEduca", "DureeTrajet",
                 "QtePriseCharge", "revenu", "DispoPayer", "SatisfOrga",
                 "VAR00018")

# Variables du score de satisfaction (11 items)
VARS_SATISF <- paste0("VAR000", 69:79)

# Revenu moyen de référence (constante de l'étude originale)
REV_MOY <- 174622.8

# Seuil disposition à payer
SEUIL_DISPO <- 50000

# ==============================================================================
# 4. FICHIERS DE SORTIE
# ==============================================================================
F_DESCR    <- file.path(DIR_OUTPUT, "01_Descriptif_Bivarie.docx")
F_MCOLLIN  <- file.path(DIR_OUTPUT, "02_Multicolinearite.docx")
F_BRUTS    <- file.path(DIR_OUTPUT, "03_Effets_Bruts.docx")
F_MODELES  <- file.path(DIR_OUTPUT, "04_Modeles_Final.docx")
F_HIERARCH <- file.path(DIR_OUTPUT, "05_Hierarchisation.docx")
F_EXPORT   <- file.path(DIR_OUTPUT, "06_Frequences_Export.xlsx")
F_LOG      <- file.path(DIR_OUTPUT, "log_RecoursSoins.txt")

# Rediriger les messages vers un log fichier + console
log_con <- file(F_LOG, open = "wt")
sink(log_con, append = FALSE, type = "message")

# ==============================================================================
# 5. CHARGEMENT DE LA BASE
# ==============================================================================
df_raw <- read_dta(file.path(DIR_DATA, BASE_SOURCE))
message("=== CONFIG chargée — base : ", BASE_SOURCE,
        " (", nrow(df_raw), " obs, ", ncol(df_raw), " variables) ===")

# ==============================================================================
# 6. FONCTIONS UTILITAIRES
# ==============================================================================

# tab_chi2() — équivalent du programme Stata tabchi2
# Produit un tableau croisé pondéré (row %) ET un test chi² non pondéré
# Retourne une liste : list(table_pond = ..., chi2 = ...)
tab_chi2 <- function(data, var_x, var_y = DEP_VAR, poids = POIDS) {
  # Tableau pondéré (row %)
  svy <- svydesign(ids = ~1, weights = as.formula(paste0("~", poids)), data = data)
  tbl <- svytable(as.formula(paste0("~", var_x, "+", var_y)), design = svy)
  tbl_pct <- prop.table(tbl, margin = 1) * 100

  # Test chi²
  chi <- chisq.test(table(data[[var_x]], data[[var_y]]))

  list(
    var      = var_x,
    table    = round(tbl_pct, 1),
    chi2_val = round(chi$statistic, 3),
    chi2_p   = round(chi$p.value, 4),
    df       = chi$parameter
  )
}

# print_chi2() — affiche le résultat de tab_chi2 dans la console
print_chi2 <- function(res) {
  cat("\n===", res$var, "×", DEP_VAR, "===\n")
  print(res$table)
  cat(sprintf("  Chi² = %.3f  df = %d  p = %.4f\n",
              res$chi2_val, res$df, res$chi2_p))
}

# add_to_doc() — ajoute un flextable à un document officer
# Crée le document s'il n'existe pas encore
add_to_doc <- function(doc_path, ft, titre = NULL) {
  if (file.exists(doc_path)) {
    doc <- read_docx(doc_path)
  } else {
    doc <- read_docx()
  }
  if (!is.null(titre)) {
    doc <- body_add_par(doc, titre, style = "heading 2")
  }
  doc <- body_add_flextable(doc, ft)
  doc <- body_add_par(doc, "")
  print(doc, target = doc_path)
  invisible(doc)
}

# ft_from_df() — convertit un data.frame en flextable prêt à insérer
ft_from_df <- function(df, caption = NULL) {
  ft <- flextable(as.data.frame(df))
  if (!is.null(caption)) ft <- set_caption(ft, caption)
  ft <- autofit(ft)
  ft
}

message("=== Fonctions utilitaires chargées ===")
