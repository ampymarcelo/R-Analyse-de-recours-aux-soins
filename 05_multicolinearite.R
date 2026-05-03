# ==============================================================================
#  05_MULTICOLINEARITE.R — Test de multicolinéarité (VIF)
#  Dépendance : 00_config.R, 02_recodage.R
#
#  Équivalences Stata → R :
#    regress Y X1 X2...  →  lm()
#    estat vif           →  car::vif()
#
#  NOTE : la régression OLS sert uniquement au calcul du VIF.
#  L'interprétation des coefficients n'est pas pertinente sur une variable
#  catégorielle → les mlogit sont dans les modules 06 et 07.
#  Seuil d'alerte VIF : valeurs > 10.
# ==============================================================================

message("--- Module 05 : Multicolinéarité (VIF) ---")

# OLS sur la variable dépendante numérique (pour le VIF uniquement)
# Équiv. : regress Type_Recours SituaMatr NivEduca revenu DispoPayer SatisfOrga VAR00018
df_vif <- df |>
  mutate(Type_Recours_num = as.integer(Type_Recours)) |>
  filter(!is.na(Type_Recours_num),
         !is.na(SituaMatr), !is.na(NivEduca), !is.na(revenu),
         !is.na(DispoPayer), !is.na(SatisfOrga), !is.na(VAR00018))

ols <- lm(Type_Recours_num ~ SituaMatr + NivEduca + revenu +
            DispoPayer + SatisfOrga + VAR00018,
          data = df_vif)

cat("\n=== Régression OLS préalable (pour VIF uniquement) ===\n")
print(summary(ols))

# VIF — équiv. estat vif
vif_vals <- car::vif(ols)
cat("\n=== Valeurs VIF (seuil d'alerte : 10) ===\n")
print(round(vif_vals, 3))

# Mise en forme et export Word
vif_df <- as.data.frame(vif_vals)
vif_df$Variable <- rownames(vif_df)
vif_df <- vif_df[, c("Variable", colnames(vif_df)[colnames(vif_df) != "Variable"])]

# Signalement des variables avec VIF > 10
if (any(vif_vals > 10)) {
  warning("VIF > 10 détecté — multicolinéarité potentielle : ",
          paste(names(vif_vals[vif_vals > 10]), collapse = ", "))
} else {
  message("Aucun VIF > 10 — pas de multicolinéarité problématique détectée.")
}

# Export Word
doc <- read_docx()
doc <- body_add_par(doc, "TEST DE MULTICOLINÉARITÉ — VIF", style = "heading 1")
doc <- body_add_par(doc, "Régression OLS préalable (coefficients indicatifs uniquement)",
                    style = "heading 2")
doc <- body_add_flextable(doc,
        ft_from_df(broom::tidy(ols) |> mutate(across(where(is.numeric), ~round(., 4))),
                   caption = "Coefficients OLS"))
doc <- body_add_par(doc, "Valeurs VIF (seuil d'alerte : 10)", style = "heading 2")
doc <- body_add_flextable(doc, ft_from_df(vif_df, caption = "VIF par variable"))
print(doc, target = F_MCOLLIN)

message("--- 05_multicolinearite terminé — fichier : ", F_MCOLLIN, " ---")
