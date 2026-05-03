# ==============================================================================
#  08_HIERARCHISATION.R — Hiérarchisation des déterminants (exclusion successive)
#  Dépendance : 00_config.R, 02_recodage.R, 07_modeles_pas_a_pas.R (fit_mlogit)
#
#  Méthode : modèle saturé (M6) puis exclusion successive d'une variable
#  pour mesurer la contribution de chaque déterminant via les RRR.
#
#  Équivalences Stata → R :
#    foreach exclure of local vars_full { ... }  →  for (exclure in vars_full)
#    mlogit Y ib(freq).(vars), rrr               →  fit_mlogit() + exp(coef())
# ==============================================================================

message("--- Module 08 : Hiérarchisation des déterminants ---")

vars_full <- c("SituaMatr", "NivEduca", "revenu",
               "DispoPayer", "SatisfOrga", "VAR00018")

# Stockage des résultats pour comparaison
resultats_hierarch <- list()

# ------------------------------------------------------------------------------
# Modèle saturé (référence — identique à M6)
# ------------------------------------------------------------------------------
message("Modèle saturé — toutes les variables")
m_sature <- fit_mlogit(vars_full)
resultats_hierarch[["Saturé"]] <- m_sature

cat("\n=== Modèle saturé ===\n")
print(round(exp(coef(m_sature)), 3))

# ------------------------------------------------------------------------------
# Exclusion successive d'une variable à la fois
# ------------------------------------------------------------------------------
for (exclure in vars_full) {
  vars_reduit <- setdiff(vars_full, exclure)
  nom_modele  <- paste0("Sans_", exclure)

  message("Modèle sans : ", exclure,
          "  (variables restantes : ", paste(vars_reduit, collapse = ", "), ")")

  m <- fit_mlogit(vars_reduit)
  resultats_hierarch[[nom_modele]] <- m

  cat(sprintf("\n=== Sans %s ===\n", exclure))
  print(round(exp(coef(m)), 3))
}

# ------------------------------------------------------------------------------
# Export Word : tableau comparatif RRR modèle saturé vs chaque exclusion
# ------------------------------------------------------------------------------
doc <- read_docx()
doc <- body_add_par(doc,
  "HIÉRARCHISATION DES DÉTERMINANTS — EXCLUSION SUCCESSIVE",
  style = "heading 1")
doc <- body_add_par(doc,
  "RRR : Relative Risk Ratios. Chaque modèle exclut successivement un déterminant.",
  style = "Normal")

for (nm in names(resultats_hierarch)) {
  m   <- resultats_hierarch[[nm]]
  rrr <- as.data.frame(round(exp(coef(m)), 3))
  rrr <- cbind(Outcome = rownames(rrr), rrr)

  doc <- body_add_par(doc, nm, style = "heading 2")
  doc <- body_add_flextable(doc,
    ft_from_df(rrr, caption = paste("RRR —", nm)))
}

print(doc, target = F_HIERARCH)

message("--- 08_hierarchisation terminé — fichier : ", F_HIERARCH, " ---")
