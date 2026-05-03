# ==============================================================================
#  02_RECODAGE.R — Création de toutes les variables catégorielles et du score
#  Dépendance : 00_config.R, 01_preparation.R
#
#  Équivalences Stata → R :
#    recode X (...), gen(Y)   →  case_when() + factor()
#    gen Y = .                →  mutate(Y = NA_real_)
#    replace Y = v if cond    →  case_when() ou ifelse()
#    scalar X = val           →  variable R ordinaire
#    egen total = rowtotal()  →  rowSums()
# ==============================================================================

message("--- Module 02 : Recodage ---")

df <- df |> mutate(

  # ----------------------------------------------------------------------------
  # 1. VARIABLE DÉPENDANTE : type de recours aux soins
  #    1=CSB/Hôpital | 2=Tradipraticien | 3=Automédication
  # ----------------------------------------------------------------------------
  Type_Recours = factor(
    case_when(
      VAR00021 %in% c(1, 2)    ~ 1L,
      VAR00021 %in% c(4, 6, 7) ~ 2L,
      VAR00021 %in% c(5, 8)    ~ 3L
    ),
    levels = 1:3,
    labels = c("CSB / Hôpital", "Tradipraticien", "Automédication")
  ),

  # ----------------------------------------------------------------------------
  # 2. DURÉE DE TRAJET (VAR00024) — seuils corrigés en continu
  # ----------------------------------------------------------------------------
  DureeTrajet = factor(
    case_when(
      VAR00024 <= 30                    ~ 1L,
      VAR00024 > 30 & VAR00024 <= 60   ~ 2L,
      VAR00024 > 60                     ~ 3L
    ),
    levels = 1:3,
    labels = c("Moins de 30 min", "Entre 30 et 60 min", "Plus de 60 min")
  ),

  # ----------------------------------------------------------------------------
  # 3. NIVEAU D'ÉDUCATION (VAR00014)
  # ----------------------------------------------------------------------------
  NivEduca = factor(
    case_when(
      VAR00014 %in% 1:3 ~ 1L,
      VAR00014 == 4     ~ 2L,
      VAR00014 == 5     ~ 3L
    ),
    levels = 1:3,
    labels = c("Primaire ou sans diplôme", "Secondaire", "Études supérieures")
  ),

  # ----------------------------------------------------------------------------
  # 4. REVENU MENSUEL (VAR00019) — référence : revenu moyen = 174 622,80 Ar
  #    Décommenter mean(VAR00019, na.rm=TRUE) si la base change
  # ----------------------------------------------------------------------------
  revenu = factor(
    case_when(
      VAR00019 <= REV_MOY               ~ 1L,
      VAR00019 >  REV_MOY               ~ 2L
    ),
    levels = 1:2,
    labels = c("Inférieur ou égal au revenu moyen",
               "Supérieur au revenu moyen")
  ),

  # ----------------------------------------------------------------------------
  # 5. DISPOSITION À PAYER (VAR00020) — seuil : 50 000 Ar
  # ----------------------------------------------------------------------------
  DispoPayer = factor(
    case_when(
      VAR00020 <= SEUIL_DISPO ~ 1L,
      VAR00020 >  SEUIL_DISPO ~ 2L
    ),
    levels = 1:2,
    labels = c("50 000 Ar ou moins", "Plus de 50 000 Ar")
  ),

  # ----------------------------------------------------------------------------
  # 6. QUALITÉ DE LA PRISE EN CHARGE (VAR00068)
  # ----------------------------------------------------------------------------
  QtePriseCharge = factor(
    case_when(
      VAR00068 == 1       ~ 1L,
      VAR00068 == 2       ~ 2L,
      VAR00068 %in% 3:4   ~ 3L
    ),
    levels = 1:3,
    labels = c("Excellente", "Bonne", "Moyenne / Mauvaise")
  ),

  # ----------------------------------------------------------------------------
  # 7. TRANCHE D'ÂGE (var101)
  #    Simplifié vs l'original (deux étapes → une seule)
  # ----------------------------------------------------------------------------
  AgeFEm2X = factor(
    case_when(
      var101 <  25              ~ 1L,
      var101 >= 25 & var101 <= 35 ~ 2L,
      var101 >  35              ~ 3L
    ),
    levels = 1:3,
    labels = c("Moins de 25 ans", "25 à 35 ans", "36 à 49 ans")
  ),

  # ----------------------------------------------------------------------------
  # 8. SITUATION MATRIMONIALE (VAR00012)
  # ----------------------------------------------------------------------------
  SituaMatr = factor(
    case_when(
      VAR00012 == 1       ~ 1L,
      VAR00012 %in% c(2,7) ~ 2L,
      VAR00012 == 3        ~ 3L,
      VAR00012 %in% 4:6   ~ 4L
    ),
    levels = 1:4,
    labels = c("Mariée légalement", "Union libre",
               "Célibataire", "Divorcée / Séparée / Veuve")
  ),

  # ----------------------------------------------------------------------------
  # 9a. SCORE DE SATISFACTION ORGANISATIONNELLE (VAR00069–VAR00079)
  #     Réponse 1 → 1 pt | Réponse 2 → 0.5 pt | Autre/NA → 0 pt
  # ----------------------------------------------------------------------------
  total_weight = rowSums(
    across(
      all_of(VARS_SATISF),
      ~ case_when(.x == 1 ~ 1, .x == 2 ~ 0.5, TRUE ~ 0)
    ),
    na.rm = TRUE
  )
) |>
  # ----------------------------------------------------------------------------
  # 9b. CATÉGORISATION DU SCORE
  #     ≥ 8 → Élevé | 6 < score < 8 → Moyen | ≤ 6 → Bas
  # ----------------------------------------------------------------------------
  mutate(
    SatisfOrga = factor(
      case_when(
        total_weight >= 8                        ~ 1L,
        total_weight >  6 & total_weight < 8    ~ 2L,
        total_weight <= 6                        ~ 3L
      ),
      levels = 1:3,
      labels = c("Élevé", "Moyen", "Bas")
    )
  )

# Vérifications rapides (équiv. tab var [iw=HHWEIGHT], missing)
vars_check <- c("Type_Recours", "DureeTrajet", "NivEduca", "revenu",
                "DispoPayer", "QtePriseCharge", "AgeFEm2X",
                "SituaMatr", "SatisfOrga")

message("--- Distributions après recodage ---")
for (v in vars_check) {
  cat("\n>>", v, "\n")
  print(table(df[[v]], useNA = "always"))
}

message("--- 02_recodage terminé ---")
