# ==============================================================================
#  03_LABELS.R — Métadonnées des variables (attributs haven + factor levels)
#  Dépendance : 00_config.R, 02_recodage.R
#
#  En R, les "label var" Stata deviennent des attributs `label` (convention haven)
#  et les "label values" deviennent les niveaux (levels) des factors.
#  Les factors créés dans 02_recodage.R ont déjà leurs labels.
#  Ce module complète les variables brutes restantes.
# ==============================================================================

message("--- Module 03 : Labels (attributs des variables) ---")

# Fonction utilitaire : attribue un attribut "label" (style haven)
set_label <- function(df, var, lbl) {
  attr(df[[var]], "label") <- lbl
  df
}

# ------------------------------------------------------------------------------
# Variables brutes non recodées
# ------------------------------------------------------------------------------
df <- df |>
  set_label("VAR00018", "Transfert monétaire FID") |>
  set_label("VAR00021", "Type de recours aux soins (brut)") |>
  set_label("VAR00024", "Durée de trajet vers la FS (minutes)") |>
  set_label("VAR00014", "Niveau d'éducation (brut)") |>
  set_label("VAR00019", "Revenu mensuel (Ariary)") |>
  set_label("VAR00020", "Somme disponible à payer (Ariary)") |>
  set_label("VAR00068", "Qualité de la prise en charge (brut)") |>
  set_label("VAR00012", "Situation matrimoniale (brut)") |>
  set_label("var101",   "Âge de la mère (années)") |>
  set_label("HHWEIGHT", "Pondération ménage")

# Labels des items de satisfaction
items_lbl <- c(
  "Satisfaction : Accessibilité géographique",
  "Satisfaction : Temps d'attente",
  "Satisfaction : Accueil du personnel",
  "Satisfaction : Disponibilité des médicaments",
  "Satisfaction : Propreté des locaux",
  "Satisfaction : Confidentialité de la consultation",
  "Satisfaction : Compétence perçue du personnel",
  "Satisfaction : Explication du diagnostic",
  "Satisfaction : Coût des soins",
  "Satisfaction : Horaires d'ouverture",
  "Satisfaction : Suivi des patients"
)
for (i in seq_along(VARS_SATISF)) {
  df <- set_label(df, VARS_SATISF[i], items_lbl[i])
}

# VAR00018 : factor Oui/Non
df <- df |>
  mutate(VAR00018 = factor(VAR00018, levels = 1:2, labels = c("Oui", "Non")))

# Attributs des variables recatégorisées (complète les factors de 02_recodage)
df <- df |>
  set_label("Type_Recours",   "Type de recours aux soins") |>
  set_label("DureeTrajet",    "Durée du trajet vers la FS") |>
  set_label("NivEduca",       "Niveau d'éducation") |>
  set_label("revenu",         "Revenu mensuel (vs moyenne)") |>
  set_label("DispoPayer",     "Disposition à payer") |>
  set_label("QtePriseCharge", "Qualité de la prise en charge") |>
  set_label("AgeFEm2X",       "Tranche d'âge de la mère") |>
  set_label("SituaMatr",      "Situation matrimoniale") |>
  set_label("total_weight",   "Score de satisfaction organisationnelle (0–11)") |>
  set_label("SatisfOrga",     "Degré de satisfaction organisationnelle")

message("--- 03_labels terminé ---")
