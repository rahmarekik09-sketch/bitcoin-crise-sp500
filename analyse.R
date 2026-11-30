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
# Règle simple et objective : le S&P 500 est « en crise » quand il est au moins
# 10 % sous son plus haut précédent (on parle de correction boursière).

## 3.1 Paramètre de la crise ---------------------------------------------------
seuil_crise <- -0.10     # -10 % par rapport au plus haut atteint jusque-là

## 3.2 Baisse depuis le plus haut ----------------------------------------------
# cummax() garde le plus haut du S&P 500 observé jusqu'à chaque date
donnees <- donnees |>
  mutate(plus_haut = cummax(sp_close),               # plus haut jusqu'ici
         baisse    = sp_close / plus_haut - 1,       # 0 = au plus haut
         crise     = baisse <= seuil_crise,          # TRUE = jour de crise
         regime    = if_else(crise, "Crise", "Hors crise"))

## 3.3 Numéroter les épisodes de crise -----------------------------------------
# Un épisode = un cycle complet « sommet -> retour au sommet » pendant lequel
# le S&P 500 est passé sous le seuil. Cela évite de couper une même crise en
# plusieurs morceaux quand l'indice oscille autour de -10 %.
donnees <- donnees |>
  mutate(cycle   = cumsum(baisse == 0),              # nouveau cycle à chaque nouveau plus haut
         episode = if_else(crise,
                           match(cycle, unique(cycle[crise])),
                           NA_integer_)) |>          # numéros 1, 2, 3...
  select(-cycle)

episodes <- donnees |>
  filter(crise) |>
  group_by(episode) |>
  summarise(debut       = min(date),                 # premier jour de crise
            fin         = max(date),                 # dernier jour de crise
            jours       = n(),                       # nombre de jours
            pire_baisse = min(baisse),               # creux de l'épisode
            .groups = "drop")

## 3.4 Contrôle ----------------------------------------------------------------
cat("Jours de crise :", sum(donnees$crise), "sur", nrow(donnees),
    "(", percent(mean(donnees$crise), accuracy = 0.1), ")\n")
cat("Nombre d'épisodes de crise :", nrow(episodes), "\n")
print(episodes, n = Inf)

## 3.5 Graphique : baisse du S&P 500 et périodes de crise ----------------------
graph_crise <- ggplot(donnees, aes(date, baisse)) +
  geom_rect(data = episodes,                         # zones grises = crises
            aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE,
            fill = couleurs[["Crise"]], alpha = 0.25) +
  geom_line(colour = couleurs[["S&P 500"]], linewidth = 1) +
  geom_hline(yintercept = seuil_crise, linetype = "dashed",
             colour = couleurs[["Crise"]], linewidth = 1) +
  scale_y_continuous(labels = percent) +
  labs(title    = "Quand le S&P 500 est-il en crise ?",
       subtitle = "Zones grises : au moins 10 % sous le plus haut précédent",
       x = NULL, y = "Baisse depuis le plus haut",
       caption = "Source : Yahoo Finance")

print(graph_crise)
ggsave("fig/03_crise.png", graph_crise, width = 14, height = 7, dpi = 150)

write_csv(donnees, "data/donnees_propres.csv")     # tableau final mis à jour


# 4. DESCRIPTIF ET GRAPHIQUES -------------------------------------------------

## 4.1 Mise en forme : un tableau « long » ------------------------------------
# Une ligne par date ET par actif : pratique pour comparer les deux actifs
rendements <- donnees |>
  select(date, regime, r_sp, r_btc) |>
  pivot_longer(c(r_sp, r_btc),
               names_to = "actif", values_to = "rendement") |>
  mutate(actif = factor(if_else(actif == "r_sp", "S&P 500", "Bitcoin"),
                        levels = c("Bitcoin", "S&P 500")))

## 4.2 Statistiques descriptives par actif et par régime ----------------------
stats <- rendements |>
  group_by(actif, regime) |>
  summarise(jours         = n(),                     # nombre de jours
            moyenne       = mean(rendement),         # rendement moyen par jour
            ecart_type    = sd(rendement),           # risque : variation typique
            asymetrie     = skewness(rendement),     # < 0 : grosses baisses
            aplatissement = kurtosis(rendement),     # > 3 : valeurs extrêmes
            pire_jour     = min(rendement),          # pire rendement journalier
            .groups = "drop")

# Affichage lisible (pourcentages) ; le CSV garde les nombres bruts
stats |>
  mutate(across(c(moyenne, ecart_type, pire_jour),
                ~ percent(.x, accuracy = 0.01))) |>
  mutate(across(c(asymetrie, aplatissement), ~ round(.x, 2))) |>
  print(width = Inf)

write_csv(stats, "data/stats_descriptives.csv")

## 4.3 Graphique 1 : évolution des prix (base 100) ----------------------------
# Les deux actifs partent de 100 le premier jour : on compare des évolutions,
# pas des niveaux de prix. Échelle logarithmique car le Bitcoin monte beaucoup.
cours <- donnees |>
  transmute(date,
            `S&P 500` = 100 * sp_close  / sp_close[1],
            Bitcoin   = 100 * btc_close / btc_close[1]) |>
  pivot_longer(-date, names_to = "actif", values_to = "indice")

graph_prix <- ggplot(cours, aes(date, indice, colour = actif)) +
  geom_rect(data = episodes,                         # zones grises = crises
            aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE,
            fill = couleurs[["Crise"]], alpha = 0.25) +
  geom_line(linewidth = 1.2) +
  scale_colour_manual(values = couleurs) +
  scale_y_log10(labels = label_number(big.mark = " ")) +
  labs(title    = "Bitcoin et S&P 500 depuis 2018",
       subtitle = "Base 100 au 1er jour, échelle logarithmique ; gris = crises",
       x = NULL, y = "Indice (base 100)",
       caption = "Source : Yahoo Finance")

print(graph_prix)
ggsave("fig/04_prix.png", graph_prix, width = 14, height = 7, dpi = 150)

## 4.4 Graphique 2 : distribution des rendements journaliers ------------------
# Même échelle pour les deux actifs : on voit que le Bitcoin varie bien plus.
# coord_cartesian() zoome sans supprimer de données.
graph_distrib <- ggplot(rendements, aes(rendement, fill = actif)) +
  geom_density(alpha = 0.7, colour = NA) +
  facet_wrap(~ actif, ncol = 1) +
  scale_fill_manual(values = couleurs) +
  scale_x_continuous(labels = percent) +
  coord_cartesian(xlim = c(-0.15, 0.15)) +
  labs(title    = "Le Bitcoin varie beaucoup plus que le S&P 500",
       subtitle = "Distribution des rendements journaliers (zoom entre -15 % et +15 %)",
       x = "Rendement journalier", y = "Densité",
       caption = "Source : Yahoo Finance") +
  theme(legend.position = "none")

print(graph_distrib)
ggsave("fig/04_distribution.png", graph_distrib,
       width = 14, height = 9, dpi = 150)

## 4.5 Graphique 3 : rendements en crise et hors crise ------------------------
graph_regime <- ggplot(rendements, aes(regime, rendement, fill = actif)) +
  geom_boxplot(outlier.alpha = 0.3) +
  scale_fill_manual(values = couleurs) +
  scale_y_continuous(labels = percent) +
  labs(title    = "Rendements journaliers : crise contre hors crise",
       subtitle = "Boîte = 50 % des jours ; points = jours extrêmes",
       x = NULL, y = "Rendement journalier",
       caption = "Source : Yahoo Finance")

print(graph_regime)
ggsave("fig/04_regime.png", graph_regime, width = 14, height = 7, dpi = 150)


# 5. CORRÉLATION ET RÉGRESSION ------------------------------------------------
# Question : quand le S&P 500 est en crise, le Bitcoin bouge-t-il avec lui
# (corrélation élevée) ou à part (corrélation faible ou négative) ?

## 5.1 Corrélation en crise et hors crise ------------------------------------
# Une corrélation proche de 1 : les deux actifs bougent ensemble (pas de
# protection). Proche de 0 ou négative : le Bitcoin pourrait diversifier.
correlations <- donnees |>
  group_by(regime) |>
  summarise(jours       = n(),
            correlation = cor(r_sp, r_btc),          # corrélation de Pearson
            .groups = "drop") |>
  bind_rows(donnees |>                               # ligne « Ensemble »
              summarise(regime      = "Ensemble",
                        jours       = n(),
                        correlation = cor(r_sp, r_btc))) |>
  mutate(ic_bas  = tanh(atanh(correlation) - 1.96 / sqrt(jours - 3)),
         ic_haut = tanh(atanh(correlation) + 1.96 / sqrt(jours - 3)))
# ic_bas / ic_haut : intervalle de confiance à 95 % (transformation de Fisher)

correlations |>
  mutate(across(c(correlation, ic_bas, ic_haut), ~ round(.x, 2))) |>
  print()

write_csv(correlations, "data/correlations.csv")

## 5.2 Régression avec interaction -------------------------------------------
# r_btc = a + b * r_sp + c * crise + d * (r_sp * crise)
# b : sensibilité du Bitcoin au S&P 500 hors crise
# b + d : sensibilité du Bitcoin au S&P 500 en crise
donnees_reg <- donnees |>
  mutate(crise_num = as.integer(crise))              # 1 = crise, 0 = hors crise

modele <- lm(r_btc ~ r_sp * crise_num, data = donnees_reg)

## 5.3 Erreurs robustes (Newey-West, ou HAC) ----------------------------------
# Les rendements ont une variance qui change dans le temps : les erreurs
# standards classiques sont alors trop optimistes. Newey-West les corrige.
# lag = 5 : on tolère un lien entre jours proches (environ une semaine).
V_hac <- NeweyWest(modele, lag = 5, prewhite = FALSE)
test_hac <- coeftest(modele, vcov. = V_hac)

resultats <- tibble(terme      = rownames(test_hac),
                    estimation = test_hac[, 1],
                    erreur_std = test_hac[, 2],
                    t          = test_hac[, 3],
                    p_valeur   = test_hac[, 4])

print(resultats, width = Inf)
write_csv(resultats, "data/regression_hac.csv")

## 5.4 Sensibilité du Bitcoin en crise (b + d) --------------------------------
b <- coef(modele)
beta_crise <- b[["r_sp"]] + b[["r_sp:crise_num"]]
se_crise   <- sqrt(V_hac["r_sp", "r_sp"] +
                   V_hac["r_sp:crise_num", "r_sp:crise_num"] +
                   2 * V_hac["r_sp", "r_sp:crise_num"])

cat("Sensibilité hors crise (b) :", round(b[["r_sp"]], 2), "\n")
cat("Sensibilité en crise (b + d) :", round(beta_crise, 2),
    "  IC 95 % : [", round(beta_crise - 1.96 * se_crise, 2), ";",
    round(beta_crise + 1.96 * se_crise, 2), "]\n")

## 5.5 Graphique : le Bitcoin suit-il le S&P 500 ? -----------------------------
graph_correl <- ggplot(donnees, aes(r_sp, r_btc)) +
  geom_point(colour = couleurs[["Crise"]], alpha = 0.35, size = 2) +
  geom_smooth(method = "lm", formula = y ~ x,
              colour = couleurs[["Bitcoin"]], fill = couleurs[["Bitcoin"]],
              alpha = 0.25, linewidth = 1.5) +
  facet_wrap(~ regime) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(labels = percent) +
  labs(title    = "Le Bitcoin suit-il le S&P 500 ?",
       subtitle = "Un point = un jour ; droite = tendance linéaire",
       x = "Rendement du S&P 500", y = "Rendement du Bitcoin",
       caption = "Source : Yahoo Finance")

print(graph_correl)
ggsave("fig/05_correlation.png", graph_correl,
       width = 14, height = 7, dpi = 150)



# 6. CORRÉLATION GLISSANTE ----------------------------------------------------
# Question : le lien entre le Bitcoin et le S&P 500 est-il stable dans le temps,
# ou monte-t-il pendant les crises ? On recalcule la corrélation jour après
# jour sur les 60 derniers jours de bourse (environ 3 mois).

## 6.1 Paramètre : taille de la fenêtre ----------------------------------------
fenetre <- 60            # 60 jours de bourse ≈ 3 mois (convention)

## 6.2 Corrélation sur fenêtre glissante ---------------------------------------
# rollapplyr() fait glisser une fenêtre ; « r » = alignée à droite : la valeur
# d'un jour utilise ce jour et les 59 précédents (aucune information du futur).
# Les 59 premiers jours n'ont pas assez d'historique : ils sont retirés.
glissante <- donnees |>
  mutate(correl = rollapplyr(cbind(r_sp, r_btc),
                             width = fenetre,
                             FUN = function(x) cor(x[, 1], x[, 2]),
                             by.column = FALSE,
                             fill = NA)) |>
  filter(!is.na(correl)) |>
  select(date, regime, correl)

## 6.3 Résumé par régime -------------------------------------------------------
# « regime » = situation du dernier jour de la fenêtre
correl_totale <- correlations$correlation[correlations$regime == "Ensemble"]

resume_glissante <- glissante |>
  group_by(regime) |>
  summarise(jours          = n(),
            correl_moyenne = mean(correl),
            correl_min     = min(correl),
            correl_max     = max(correl),
            .groups = "drop") |>
  mutate(across(c(correl_moyenne, correl_min, correl_max), ~ round(.x, 2)))

print(resume_glissante)

cat("Corrélation glissante la plus basse :",
    round(min(glissante$correl), 2), "le",
    format(glissante$date[which.min(glissante$correl)]), "\n")
cat("Corrélation glissante la plus haute :",
    round(max(glissante$correl), 2), "le",
    format(glissante$date[which.max(glissante$correl)]), "\n")

write_csv(glissante, "data/correlation_glissante.csv")

## 6.4 Graphique : corrélation glissante ---------------------------------------
graph_glissante <- ggplot(glissante, aes(date, correl)) +
  geom_rect(data = episodes,                         # zones grises = crises
            aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE,
            fill = couleurs[["Crise"]], alpha = 0.25) +
  geom_hline(yintercept = 0, linetype = "dashed",    # repère : aucun lien
             colour = couleurs[["Crise"]], linewidth = 1) +
  geom_hline(yintercept = correl_totale, linetype = "dotted",
             colour = couleurs[["Crise"]], linewidth = 1) +
  geom_line(colour = couleurs[["Bitcoin"]], linewidth = 1.2) +
  labs(title    = "Le lien Bitcoin / S&P 500 change-t-il dans le temps ?",
       subtitle = "Corrélation sur 60 jours ; gris = crises ; pointillé = toute la période",
       x = NULL, y = "Corrélation glissante",
       caption = "Source : Yahoo Finance")

print(graph_glissante)
ggsave("fig/06_correlation_glissante.png", graph_glissante,
       width = 14, height = 7, dpi = 150)


# 7. PORTEFEUILLES ------------------------------------------------------------
# Question : ajouter un peu de Bitcoin à un portefeuille d'actions réduit-il
# les pertes en crise ? On compare des portefeuilles « S&P 500 + Bitcoin ».
# Hypothèses simples : rééquilibrage chaque jour, aucun frais.
# Ce sont des simulations sur le passé, pas un conseil d'investissement.

## 7.1 Paramètres --------------------------------------------------------------
poids_btc <- c(0, 0.05, 0.10, 0.20)   # part du Bitcoin : 0 %, 5 %, 10 %, 20 %
jours_an  <- 252                      # jours de bourse par an (convention)

etiquettes <- paste0(round(100 * poids_btc), " % Bitcoin")
etiquettes[1] <- "S&P 500 seul"

## 7.2 Rendements des portefeuilles --------------------------------------------
# Un portefeuille additionne des rendements SIMPLES (pas logarithmiques) :
# on convertit donc avec exp(r) - 1 avant de pondérer.
simples <- donnees |>
  transmute(date, regime, crise,
            s_sp  = exp(r_sp)  - 1,
            s_btc = exp(r_btc) - 1)

portefeuilles <- bind_rows(lapply(poids_btc, function(w) {
  simples |>
    mutate(poids     = w,
           rendement = (1 - w) * s_sp + w * s_btc)   # rendement du jour
})) |>
  mutate(portefeuille = factor(poids, levels = poids_btc,
                               labels = etiquettes)) |>
  group_by(portefeuille) |>
  arrange(date, .by_group = TRUE) |>
  mutate(valeur    = 100 * cumprod(1 + rendement),   # base 100
         plus_haut = cummax(valeur),
         baisse    = valeur / plus_haut - 1) |>      # 0 = au plus haut
  ungroup()

## 7.3 Tableau comparatif -------------------------------------------------------
resultats_port <- portefeuilles |>
  group_by(portefeuille) |>
  summarise(rendement_annuel = (last(valeur) / 100)^(jours_an / n()) - 1,
            volatilite       = sd(rendement) * sqrt(jours_an),
            creux_max        = min(baisse),                     # pire baisse
            volat_crise      = sd(rendement[crise]) * sqrt(jours_an),
            pire_jour_crise  = min(rendement[crise]),
            cumul_crise      = prod(1 + rendement[crise]) - 1,  # jours de crise
            .groups = "drop")

resultats_port |>
  mutate(across(-portefeuille, ~ percent(.x, accuracy = 0.1))) |>
  print(width = Inf)

write_csv(resultats_port, "data/portefeuilles.csv")

## 7.4 Graphique 1 : valeur des portefeuilles (base 100) -----------------------
# Dégradé du bleu (S&P 500 seul) à l'orange (plus de Bitcoin) : mêmes couleurs
palette_port <- colorRampPalette(c(couleurs[["S&P 500"]],
                                   couleurs[["Bitcoin"]]))(length(poids_btc))
names(palette_port) <- etiquettes

graph_valeur <- ggplot(portefeuilles, aes(date, valeur, colour = portefeuille)) +
  geom_rect(data = episodes,                         # zones grises = crises
            aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE,
            fill = couleurs[["Crise"]], alpha = 0.25) +
  geom_line(linewidth = 1.2) +
  scale_colour_manual(values = palette_port) +
  scale_y_log10(labels = label_number(big.mark = " ")) +
  labs(title    = "Valeur des portefeuilles S&P 500 + Bitcoin",
       subtitle = "Base 100, échelle logarithmique, rééquilibrage quotidien ; gris = crises",
       x = NULL, y = "Valeur (base 100)",
       caption = "Source : Yahoo Finance")

print(graph_valeur)
ggsave("fig/07_valeur.png", graph_valeur, width = 14, height = 7, dpi = 150)

## 7.5 Graphique 2 : baisse depuis le plus haut --------------------------------
# C'est le graphique clé : en crise, la baisse est-elle plus faible
# quand on ajoute du Bitcoin ?
graph_baisse <- ggplot(portefeuilles, aes(date, baisse, colour = portefeuille)) +
  geom_rect(data = episodes,
            aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE,
            fill = couleurs[["Crise"]], alpha = 0.25) +
  geom_line(linewidth = 1.2) +
  scale_colour_manual(values = palette_port) +
  scale_y_continuous(labels = percent) +
  labs(title    = "Le Bitcoin réduit-il la baisse du portefeuille ?",
       subtitle = "Baisse depuis le plus haut précédent ; gris = crises",
       x = NULL, y = "Baisse depuis le plus haut",
       caption = "Source : Yahoo Finance")

print(graph_baisse)
ggsave("fig/07_baisse.png", graph_baisse, width = 14, height = 7, dpi = 150)


# 8. ROBUSTESSE ---------------------------------------------------------------
# À compléter


# 9. EXPORT -------------------------------------------------------------------
# À compléter
