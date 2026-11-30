###############################################################################
# Le Bitcoin protège-t-il un portefeuille en cas de crise boursière ?
# Analyse exploratoire : BTC-USD contre S&P 500, depuis 2018
# ESSAI - 1re année d'ingénierie statistique
# Auteure : Rahma Rekik
###############################################################################


# 1. PARAMÈTRES ---------------------------------------------------------------

## 1.1 Installation conditionnelle des packages -------------------------------
# tidyverse est chargé en dernier pour que ses fonctions (ex. first, last)
# ne soient pas masquées par celles de quantmod / xts
paquets <- c("quantmod", "zoo", "sandwich", "lmtest",
             "scales", "patchwork", "qrcode", "moments", "knitr",
             "tidyverse")

# On n'installe que les packages absents de la machine
manquants <- paquets[!vapply(paquets, requireNamespace,
                             logical(1), quietly = TRUE)]

options(timeout = 600)   # 10 min pour télécharger (60 s par défaut)

if (length(manquants) > 0) {
  install.packages(manquants, repos = "https://cloud.r-project.org")
}

# Chargement de tous les packages
invisible(lapply(paquets, library, character.only = TRUE))

## 1.2 Réglages généraux ------------------------------------------------------
set.seed(42)                               # tirages aléatoires reproductibles

date_debut <- as.Date("2018-01-01")        # début de la période étudiée
date_fin   <- as.Date("2026-11-30")        # date figée : période stable

dir.create("data", showWarnings = FALSE)   # dossier des données
dir.create("fig",  showWarnings = FALSE)   # dossier des graphiques

## 1.3 Les 3 couleurs fixes ---------------------------------------------------
couleurs <- c(
  "Bitcoin" = "#E69F00",   # orange
  "S&P 500" = "#0072B2",   # bleu
  "Crise"   = "#6E6E6E"    # gris : périodes de crise et repères
)

## 1.4 Thème commun pour le poster A0 -----------------------------------------
theme_poster <- theme_minimal(base_size = 24) +
  theme(
    plot.title       = element_text(face = "bold", size = 32),
    plot.subtitle    = element_text(size = 26),
    plot.caption     = element_text(size = 18, colour = couleurs[["Crise"]]),
    plot.title.position = "plot",          # titre aligné à gauche de l'image
    axis.title       = element_text(size = 24),
    axis.text        = element_text(size = 22),
    legend.position  = "top",
    legend.title     = element_blank(),
    legend.text      = element_text(size = 24),
    strip.text       = element_text(face = "bold", size = 24),
    panel.grid.minor = element_blank()     # moins de lignes inutiles
  )

theme_set(theme_poster)                    # appliqué à tous les graphiques


# 2. DONNÉES ------------------------------------------------------------------

## 2.1 Téléchargement avec solution de secours --------------------------------
# La fonction télécharge un cours, le sauvegarde en CSV, et relit ce CSV
# si le téléchargement échoue
telecharger <- function(symbole, fichier) {
  tryCatch(
    {
      brut <- getSymbols(symbole, src = "yahoo",         # source : Yahoo
                         from = date_debut, to = date_fin,
                         auto.assign = FALSE)            # résultat dans brut
      tableau <- tibble(date  = as.Date(index(brut)),    # dates
                        close = as.numeric(Cl(brut)))    # cours de clôture
      write_csv(tableau, fichier)                        # copie de secours
      message("Téléchargement réussi : ", symbole)
      tableau                                            # valeur renvoyée
    },
    error = function(e) {                                # en cas d'échec
      if (!file.exists(fichier)) {
        stop("Téléchargement impossible et aucun CSV : ", fichier)
      }
      message("Téléchargement impossible, lecture du CSV : ", fichier)
      read_csv(fichier, col_types = cols(date  = col_date(),
                                         close = col_double()))
    }
  )
}

sp_brut  <- telecharger("^GSPC",   "data/sp500.csv")
btc_brut <- telecharger("BTC-USD", "data/btc.csv")

## 2.2 Doublons et période ----------------------------------------------------
# Nombre de dates répétées dans chaque source
doublons <- c(sp500 = sum(duplicated(sp_brut$date)),
              btc   = sum(duplicated(btc_brut$date)))

sp <- sp_brut |>
  filter(date >= date_debut, date < date_fin) |>   # jour en cours exclu
  distinct(date, .keep_all = TRUE) |>              # une ligne par date
  rename(sp_close = close)

btc <- btc_brut |>
  filter(date >= date_debut, date < date_fin) |>
  distinct(date, .keep_all = TRUE) |>
  rename(btc_close = close)

## 2.3 Alignement des dates ----------------------------------------------------
# Jointure interne AVANT les rendements : on garde les dates communes.
# Le rendement du Bitcoin du lundi couvre ainsi vendredi -> lundi,
# exactement comme celui du S&P 500
prix <- inner_join(sp, btc, by = "date") |>
  arrange(date)                                    # ordre chronologique

## 2.4 Contrôle qualité --------------------------------------------------------
valeurs_manquantes <- colSums(is.na(prix))         # NA par colonne
dates_perdues      <- nrow(sp) - nrow(prix)        # dates S&P sans Bitcoin

cat("Lignes :", nrow(prix), "\n")
cat("Période :", format(min(prix$date)), "à", format(max(prix$date)), "\n")
cat("Dates S&P 500 sans cours Bitcoin :", dates_perdues, "\n")
cat("Doublons de dates :\n")
print(doublons)
cat("Valeurs manquantes :\n")
print(valeurs_manquantes)

## 2.5 Rendements logarithmiques -----------------------------------------------
# Les jours sans cours sont retirés (on n'invente pas de prix) : le rendement
# suivant couvre alors la même durée pour les deux actifs
donnees <- prix |>
  drop_na(sp_close, btc_close) |>
  mutate(r_sp  = log(sp_close  / lag(sp_close)),   # rendement S&P 500
         r_btc = log(btc_close / lag(btc_close))) |>
  drop_na(r_sp, r_btc)                             # 1re ligne sans rendement

## 2.6 Valeurs extrêmes --------------------------------------------------------
# Repérées à plus de 4 écarts-types de la moyenne, mais NON supprimées :
# les jours de crise sont justement des valeurs extrêmes
donnees <- donnees |>
  mutate(extreme = abs(r_sp  - mean(r_sp))  > 4 * sd(r_sp) |
                   abs(r_btc - mean(r_btc)) > 4 * sd(r_btc))

cat("Jours extrêmes conservés :", sum(donnees$extreme), "\n")
print(donnees |> filter(extreme) |> select(date, r_sp, r_btc), n = Inf)

write_csv(donnees, "data/donnees_propres.csv")     # tableau final


# 3. DÉFINITION DE LA CRISE ---------------------------------------------------
# À compléter


# 4. DESCRIPTIF ET GRAPHIQUES -------------------------------------------------
# À compléter


# 5. CORRÉLATION ET RÉGRESSION ------------------------------------------------
# À compléter


# 6. CORRÉLATION GLISSANTE ----------------------------------------------------
# À compléter


# 7. PORTEFEUILLES ------------------------------------------------------------
# À compléter


# 8. ROBUSTESSE ---------------------------------------------------------------
# À compléter


# 9. EXPORT -------------------------------------------------------------------
# À compléter
