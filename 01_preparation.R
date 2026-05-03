# ==============================================================================
#  01_PREPARATION.R — Sélection des variables et de l'échantillon
#  Dépendance : 00_config.R
#
#  Équivalences Stata → R :
#    keep varlist    →  select()
#    keep if cond    →  filter()
#    drop var        →  select(-var)
#    tab1 varlist    →  lapply + table (taux de non-réponse)
# ==============================================================================

message("--- Module 01 : Préparation de la base ---")

# Variables brutes à conserver (sources uniquement)
vars_garder <- c(
  "VAR00021", "VAR00024", "VAR00014", "VAR00019", "VAR00020", "VAR00068",
  "VAR00012", "VAR00018", "VAR00008", "var101",
  "VAR00069", "VAR00070", "VAR00071", "VAR00072", "VAR00073", "VAR00074",
  "VAR00075", "VAR00076", "VAR00077", "VAR00078", "VAR00079",
  "HHWEIGHT"
)

# Restriction aux variables utiles
df <- df_raw |>
  select(all_of(vars_garder)) |>
  # Filtre : mères d'enfants (VAR00008 == 1) — équiv. keep if VAR00008==1
  filter(VAR00008 == 1) |>
  select(-VAR00008)   # variable de filtre inutile ensuite

message("Nb observations après filtre : ", nrow(df))

# ------------------------------------------------------------------------------
# Taux de non-réponse sur les variables explicatives brutes
# Équivalent de : tab1 VAR00021 VAR00024 ...
# ------------------------------------------------------------------------------
vars_nonrep <- c(
  "VAR00021", "VAR00024", "VAR00014", "VAR00019", "VAR00020", "VAR00068",
  "VAR00012", "VAR00018", "var101",
  VARS_SATISF
)

message("--- Taux de non-réponse (variables brutes) ---")

taux_nr <- sapply(vars_nonrep, function(v) {
  n_tot <- nrow(df)
  n_na  <- sum(is.na(df[[v]]))
  c(
    N_total    = n_tot,
    N_manquant = n_na,
    Pct_manq   = round(n_na / n_tot * 100, 1)
  )
}) |> t() |> as.data.frame()

print(taux_nr)

message("--- 01_preparation terminé ---")
