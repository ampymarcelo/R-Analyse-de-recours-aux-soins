# ==============================================================================
#  06_EFFETS_BRUTS.R — Effets bruts : mlogit univarié (RRR) par variable
#  Dépendance : 00_config.R, 02_recodage.R
#
#  Équivalences Stata → R :
#    mlogit Y ib(freq).(X), rrr  →  nnet::multinom(Y ~ X, weights=)
#                                    + exp(coef()) pour les RRR
#    eststo / esttab             →  modelsummary::modelsummary()
#
#  NOTE : nnet::multinom() utilise le premier niveau du factor comme référence.
#  Pour correspondre à ib(freq). (référence = modalité la plus fréquente),
#  on réordonne les factors avec fct_infreq() avant chaque modèle.
# ==============================================================================

message("--- Module 06 : Effets bruts (mlogit univarié) ---")

vars_bruts <- c("AgeFEm2X", "SituaMatr", "NivEduca", "DureeTrajet",
                "revenu", "DispoPayer", "SatisfOrga", "VAR00018")

# Fonction : mlogit univarié + extraction RRR
mlogit_brut <- function(var_x, data = df, poids = POIDS) {
  # Référence = modalité la plus fréquente (équiv. ib(freq).)
  data <- data |>
    mutate(
      across(all_of(c(DEP_VAR, var_x)), fct_infreq)
    ) |>
    filter(!is.na(.data[[DEP_VAR]]), !is.na(.data[[var_x]]))

  w <- data[[poids]]

  m <- nnet::multinom(
    as.formula(paste(DEP_VAR, "~", var_x)),
    data    = data,
    weights = w,
    trace   = FALSE
  )

  list(
    var   = var_x,
    model = m,
    rrr   = exp(coef(m)),
    ci    = exp(confint(m))
  )
}

# Modèle vide (constante seule)
message("Modèle vide (référence)")
m_vide <- nnet::multinom(
  as.formula(paste(DEP_VAR, "~ 1")),
  data    = df |> filter(!is.na(.data[[DEP_VAR]])),
  weights = df |> filter(!is.na(.data[[DEP_VAR]])) |> pull(POIDS),
  trace   = FALSE
)
cat("\n=== Modèle vide ===\n")
print(summary(m_vide))

# Effets bruts par variable
modeles_bruts <- list()

for (v in vars_bruts) {
  message("Effet brut : ", v)
  res <- mlogit_brut(v)
  modeles_bruts[[v]] <- res$model

  cat("\n===", v, "— RRR ===\n")
  print(round(res$rrr, 3))
}

# Export Word : tableau récapitulatif des effets bruts
doc <- read_docx()
doc <- body_add_par(doc, "EFFETS BRUTS — MLOGIT UNIVARIÉ (RRR)", style = "heading 1")

for (v in vars_bruts) {
  rrr_df <- as.data.frame(round(exp(coef(modeles_bruts[[v]])), 3))
  rrr_df <- cbind(Outcome = rownames(rrr_df), rrr_df)

  doc <- body_add_par(doc, paste("Effet brut :", v), style = "heading 2")
  doc <- body_add_flextable(doc,
    ft_from_df(rrr_df, caption = paste("RRR —", v, "× Type_Recours")))
}

print(doc, target = F_BRUTS)

message("--- 06_effets_bruts terminé — fichier : ", F_BRUTS, " ---")
