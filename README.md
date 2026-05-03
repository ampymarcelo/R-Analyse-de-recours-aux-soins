# Recours aux soins — Version R
## Traduction du projet Stata vers R

---

## Structure du projet

```
Recours_Soins_R/
├── MASTER.R
├── README.md
├── config/
│   └── 00_config.R               ← Chemins, packages, fonctions utilitaires
├── modules/
│   ├── 01_preparation.R          ← select() + filter() + taux non-réponse
│   ├── 02_recodage.R             ← case_when() + factor() + rowSums()
│   ├── 03_labels.R               ← attributs haven (attr "label")
│   ├── 04_descriptif.R           ← svytable() + chisq.test() + officer
│   ├── 05_multicolinearite.R     ← lm() + car::vif()
│   ├── 06_effets_bruts.R         ← nnet::multinom() univarié + exp(coef())
│   ├── 07_modeles_pas_a_pas.R    ← multinom() M0–M6 + modelsummary + xlsx
│   └── 08_hierarchisation.R      ← exclusion successive + export Word
├── data/
│   └── BaseCible_RecoursSoins.dta
└── output/
    ├── 01_Descriptif_Bivarie.docx
    ├── 02_Multicolinearite.docx
    ├── 03_Effets_Bruts.docx
    ├── 04_Modeles_Final.docx
    ├── 05_Hierarchisation.docx
    ├── 06_Frequences_Export.xlsx
    └── log_RecoursSoins.txt
```

---

## Tableau de correspondance Stata → R

| Stata | R | Package |
|---|---|---|
| `use file.dta` | `haven::read_dta()` | haven |
| `keep varlist` | `dplyr::select()` | dplyr |
| `keep if cond` | `dplyr::filter()` | dplyr |
| `recode X (...), gen(Y)` | `case_when()` + `factor()` | dplyr |
| `label var` | `attr(df$v, "label") <-` | base R |
| `label values X lbl` | `factor(levels=, labels=)` | base R |
| `tab X Y [iw=W], row` | `svytable()` + `prop.table()` | survey |
| `tab X Y, chi2` | `chisq.test()` | base R |
| `regress Y X1 X2` | `lm()` | base R |
| `estat vif` | `car::vif()` | car |
| `mlogit Y ib(freq).(X), rrr` | `nnet::multinom()` + `fct_infreq()` + `exp(coef())` | nnet, forcats |
| `eststo M0` / `esttab` | liste R + `modelsummary()` | modelsummary |
| `lroc` | `pROC::multiclass.roc()` | pROC |
| `asdoc tab ...` | `officer` + `flextable` | officer, flextable |
| `putexcel` | `openxlsx::write.xlsx()` | openxlsx |
| `scalar x = val` | `x <- val` | base R |
| `foreach v of local` | `for (v in vec)` | base R |
| `svyset [pweight=W]` | `survey::svydesign(weights=~W)` | survey |

---

## Packages requis

```r
install.packages(c(
  "haven", "dplyr", "tidyr", "forcats", "survey",
  "nnet", "car", "pROC", "modelsummary",
  "officer", "openxlsx", "flextable", "broom", "scales"
))
```

---

## Points d'attention spécifiques R

### Modalité de référence (`ib(freq).` en Stata)
En Stata, `ib(freq).` choisit automatiquement la modalité la plus fréquente comme référence. En R, `nnet::multinom()` prend le **premier niveau** du factor. La fonction `forcats::fct_infreq()` réordonne les niveaux par fréquence décroissante pour reproduire ce comportement.

### Pondération
`nnet::multinom()` accepte l'argument `weights =` mais il est traité comme des **poids de fréquence** (frequency weights), pas de probabilité. Pour une inférence strictement correcte avec des poids d'enquête, utiliser `survey::svymultinom()` du package **svyVGAM** en complément.

### Courbe ROC multinomiale
`pROC::multiclass.roc()` calcule l'AUC pour les problèmes à plus de 2 classes (Hand & Till 2001). Elle remplace `lroc` de Stata qui n'est applicable qu'en logistique binaire.

### Export Word
Les fichiers `.doc` de `asdoc` (Stata) deviennent des `.docx` produits par `officer` + `flextable`. Le formatage peut différer légèrement.
