# ==============================================================================
#  04_DESCRIPTIF.R — Analyse bivariée pondérée + tests du chi²
#  Dépendance : 00_config.R, 02_recodage.R, 03_labels.R
#
#  Équivalences Stata → R :
#    svyset + svy tab X Y, row  →  survey::svytable() + prop.table()
#    tab X Y, chi2              →  chisq.test()
#    asdoc (export Word)        →  officer + flextable
# ==============================================================================

message("--- Module 04 : Analyse descriptive et bivariée ---")

# Plan de sondage pondéré (équiv. svyset [pweight=HHWEIGHT])
svy <- svydesign(ids = ~1,
                 weights = as.formula(paste0("~", POIDS)),
                 data = df)

# ------------------------------------------------------------------------------
# Fonction locale : tableau croisé pondéré + chi² + export Word
# ------------------------------------------------------------------------------
run_tabchi2 <- function(var_x, doc_path, titre_section = NULL) {

  res <- tab_chi2(df, var_x)
  print_chi2(res)

  # Mise en forme : tableau row % avec colonne chi²
  tbl_df <- as.data.frame(res$table)
  colnames(tbl_df)[colnames(tbl_df) == "Freq"] <- "N pondéré (%)"

  cap <- sprintf("%s × %s | Chi²=%.3f df=%d p=%.4f",
                 var_x, DEP_VAR, res$chi2_val, res$df, res$chi2_p)

  ft <- ft_from_df(tbl_df, caption = cap)

  titre <- titre_section %||% paste("Tableau :", var_x, "×", DEP_VAR)
  add_to_doc(doc_path, ft, titre = titre)

  invisible(res)
}

# Opérateur null-coalesce simplifié
`%||%` <- function(a, b) if (!is.null(a)) a else b

# ------------------------------------------------------------------------------
# Initialiser le document Word de sortie
# ------------------------------------------------------------------------------
doc <- read_docx()
doc <- body_add_par(doc, "ANALYSE DESCRIPTIVE ET BIVARIÉE — RECOURS AUX SOINS",
                    style = "heading 1")

# Distribution de la variable dépendante
tbl_dep <- svytable(as.formula(paste0("~", DEP_VAR)), design = svy)
tbl_dep_df <- as.data.frame(tbl_dep)
colnames(tbl_dep_df) <- c("Type de recours", "Effectif pondéré")

doc <- body_add_par(doc, "Distribution du type de recours aux soins",
                    style = "heading 2")
doc <- body_add_flextable(doc, ft_from_df(tbl_dep_df))
print(doc, target = F_DESCR)

cat("\n=== Distribution Type_Recours ===\n")
print(tbl_dep)

# ------------------------------------------------------------------------------
# Tableaux bivariés par groupe de facteurs
# ------------------------------------------------------------------------------

# Facteurs socio-démographiques
message("-- Facteurs socio-démographiques --")
for (v in c("AgeFEm2X", "SituaMatr", "NivEduca", "revenu", "DispoPayer")) {
  run_tabchi2(v, F_DESCR)
}

# Accès géographique
message("-- Accès géographique --")
run_tabchi2("DureeTrajet", F_DESCR, "Accès géographique : DureeTrajet")

# Qualité des soins perçue
message("-- Qualité des soins --")
run_tabchi2("QtePriseCharge", F_DESCR)
run_tabchi2("SatisfOrga",     F_DESCR)

# Transfert monétaire FID
message("-- Transfert monétaire FID --")
run_tabchi2("VAR00018", F_DESCR)

message("--- 04_descriptif terminé — fichier : ", F_DESCR, " ---")
