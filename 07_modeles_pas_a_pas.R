# ==============================================================================
#  07_MODELES_PAS_A_PAS.R — Modèles mlogit pas-à-pas M0–M6
#  Dépendance : 00_config.R, 02_recodage.R
#
#  Équivalences Stata → R :
#    mlogit Y ib(freq).(X1 X2) [iw=W]  →  nnet::multinom(Y ~ X1+X2, weights=W)
#    eststo Mx                          →  liste R : modeles[[" Mx"]]
#    esttab M0...M6 using file.rtf      →  modelsummary::modelsummary()
#    lroc                               →  pROC::multiclass.roc()
#    putexcel                           →  openxlsx::write.xlsx()
#
#  NOTE sur la référence : fct_infreq() positionne la modalité la plus
#  fréquente en premier niveau (équiv. ib(freq).).
# ==============================================================================

message("--- Module 07 : Modèles pas-à-pas M0–M6 ---")

# Prépare les données : reference = modalité la plus fréquente pour chaque factor
prep_data <- function(vars_x, data = df) {
  data |>
    mutate(across(all_of(c(DEP_VAR, vars_x)), fct_infreq)) |>
    filter(if_all(all_of(c(DEP_VAR, vars_x)), ~ !is.na(.)))
}

# Fonction générique : ajuste un mlogit pondéré
fit_mlogit <- function(vars_x, data = df) {
  d <- prep_data(vars_x, data)
  w <- d[[POIDS]]
  formule <- if (length(vars_x) == 0) {
    as.formula(paste(DEP_VAR, "~ 1"))
  } else {
    as.formula(paste(DEP_VAR, "~", paste(vars_x, collapse = " + ")))
  }
  nnet::multinom(formule, data = d, weights = w, trace = FALSE)
}

# ==============================================================================
# AJUSTEMENT DES MODÈLES M0–M6
# ==============================================================================
modeles <- list(
  M0 = fit_mlogit(character(0)),
  M1 = fit_mlogit(c("SituaMatr")),
  M2 = fit_mlogit(c("SituaMatr", "NivEduca")),
  M3 = fit_mlogit(c("SituaMatr", "NivEduca", "revenu")),
  M4 = fit_mlogit(c("SituaMatr", "NivEduca", "revenu", "DispoPayer")),
  M5 = fit_mlogit(c("SituaMatr", "NivEduca", "revenu", "DispoPayer", "SatisfOrga")),
  M6 = fit_mlogit(c("SituaMatr", "NivEduca", "revenu", "DispoPayer",
                    "SatisfOrga", "VAR00018"))
)

# Résumés console
for (nm in names(modeles)) {
  cat("\n===", nm, "===\n")
  print(summary(modeles[[nm]]))
}

# ==============================================================================
# COURBE ROC — modèle complet M6 (équiv. lroc après mlogit)
# ==============================================================================
d_m6   <- prep_data(c("SituaMatr", "NivEduca", "revenu", "DispoPayer",
                       "SatisfOrga", "VAR00018"))
probs  <- predict(modeles$M6, newdata = d_m6, type = "probs")
actual <- as.numeric(d_m6[[DEP_VAR]])

roc_multi <- pROC::multiclass.roc(actual, probs)
cat(sprintf("\nAUC (modèle M6) : %.4f\n", pROC::auc(roc_multi)))

# ==============================================================================
# TABLEAU COMPARATIF M0–M6 (équiv. esttab)
# Sortie : document Word avec modelsummary
# ==============================================================================
tbl_modeles <- modelsummary(
  modeles,
  exponentiate = TRUE,           # RRR (équiv. rrr dans Stata)
  statistic    = "({p.value})",  # p-values entre parenthèses
  stars        = c("*" = 0.1, "**" = 0.05, "***" = 0.01),
  fmt          = 2,
  output       = "flextable",
  title        = "Modèles mlogit pas-à-pas — Recours aux soins (Madagascar)"
)

doc <- read_docx()
doc <- body_add_par(doc, "MODÈLES MLOGIT PAS-À-PAS M0–M6", style = "heading 1")
doc <- body_add_par(doc,
  sprintf("AUC modèle M6 = %.4f", pROC::auc(roc_multi)),
  style = "Normal")
doc <- body_add_flextable(doc, tbl_modeles)
print(doc, target = F_MODELES)

# ==============================================================================
# EXPORT EXCEL : distribution de Type_Recours (équiv. putexcel)
# ==============================================================================
freq_dep <- as.data.frame(table(df[[DEP_VAR]]))
colnames(freq_dep) <- c("Type de recours", "Fréquence")

wb <- createWorkbook()
addWorksheet(wb, "Fréquences")
writeData(wb, sheet = "Fréquences", freq_dep, startRow = 1, startCol = 1)
saveWorkbook(wb, F_EXPORT, overwrite = TRUE)

message("--- 07_modeles_pas_a_pas terminé ---")
message("    Word  : ", F_MODELES)
message("    Excel : ", F_EXPORT)
