# Partie 2 – Ce qui est lié à l’attachement à l’environnement

# ---- Préparation des données ----
library(ggplot2) # Pour les graphiques en barres empilées
chemin <- "data/ESS9e03_3.csv"
data_ESS <- read.csv(chemin, header = TRUE, sep = ",", dec = ".", encoding = "UTF-8")
variables <- c("cntry", "agea", "impenv", "edlvdfr", "lrscale", "hinctnta", "gndr")
data_ESS_analyse <- data_ESS[data_ESS$cntry == "FR", variables]

# Nettoyage des données
data_ESS_analyse$impenv[data_ESS_analyse$impenv %in% c(7, 8, 9)] <- NA
data_ESS_analyse$edlvdfr[data_ESS_analyse$edlvdfr %in% c(5554, 7777, 8888, 9999)] <- NA
data_ESS_analyse$lrscale[data_ESS_analyse$lrscale %in% c(77, 88, 99)] <- NA

# On inverse l'échelle pour que 6 = très attaché, comme dans les parties 1 et 3
data_ESS_analyse$impenv <- 7 - data_ESS_analyse$impenv

# Création des variables catégorielles
# Importance accordée à l'environnement
data_ESS_analyse$impenv_fac <- factor(data_ESS_analyse$impenv, levels = 1:6,
                                      labels = c("1 - Pas du tout",
                                                 "2 - Pas semblable",
                                                 "3 - Un peu semblable",
                                                 "4 - Plutôt semblable",
                                                 "5 - Semblable",
                                                 "6 - Tout à fait"),
                                      ordered = TRUE)
# Groupes d'âge
data_ESS_analyse$groupe_age <- cut(data_ESS_analyse$agea,
                                   breaks = c(15, 25, 35, 45, 55, 65, 75, Inf), right = FALSE,
                                   labels = c("15-24 ans", "25-34 ans", "35-44 ans", "45-54 ans",
                                              "55-64 ans", "65-74 ans", "75 ans et +"))
# Regroupement des niveaux d'études
data_ESS_analyse$niv_etude <- NA_character_
data_ESS_analyse$niv_etude[data_ESS_analyse$edlvdfr %in% 1:3] <- "Sans diplôme"
data_ESS_analyse$niv_etude[data_ESS_analyse$edlvdfr %in% 4:5] <- "Jusqu'au brevet"
data_ESS_analyse$niv_etude[data_ESS_analyse$edlvdfr %in% 6:11] <- "Jusqu'au bac"
data_ESS_analyse$niv_etude[data_ESS_analyse$edlvdfr %in% 12:18] <- "Bac+2/3"
data_ESS_analyse$niv_etude[data_ESS_analyse$edlvdfr %in% 19:24] <- "Bac+5"
data_ESS_analyse$niv_etude[data_ESS_analyse$edlvdfr %in% 25:26] <- "Supérieur à bac+5"
data_ESS_analyse$niv_etude <- factor(data_ESS_analyse$niv_etude,
                                     levels = c("Sans diplôme", "Jusqu'au brevet", "Jusqu'au bac",
                                                "Bac+2/3", "Bac+5", "Supérieur à bac+5"),
                                     ordered = TRUE)
# Chiffres utilisés dans le texte
repondants <- data_ESS_analyse[!is.na(data_ESS_analyse$impenv), ]
nrow(repondants) # Nombre de répondants
round(100 * prop.table(table(repondants$impenv)), 1) # Part de chaque réponse
round(100 * mean(repondants$impenv >= 5), 1) # Part des réponses 5 ou 6

# ---- Figure 3 – Âge selon l’attachement à l’environnement ----
# Corrélation de Spearman
cor_spearman_age <- cor.test(data_ESS_analyse$impenv, data_ESS_analyse$agea, method = "spearman")

# Graphique : distribution de l'âge selon l'importance accordée à l'environnement
boxplot(agea ~ impenv, data = data_ESS_analyse, col = "#DB8782",
        main = "Distribution de l'âge selon l'importance accordée à l'environnement",
        xlab = "Importance accordée à l'environnement", ylab = "Âge")
moyennes_age <- tapply(data_ESS_analyse$agea, data_ESS_analyse$impenv, mean, na.rm = TRUE)
print(moyennes_age)
abline(h = 50, lty = 2, lwd = 1.5, col = "gray30")
points(x = seq_along(moyennes_age), y = moyennes_age, pch = 16, col = "red", cex = 1.4)
legend("topleft", legend = c("Moyennes d'âge", "50 ans"), pch = c(16, NA), lty = c(NA, 2),
       lwd = c(NA, 1.5), col = c("red", "gray30"), cex = 0.8, bg = "white")

# Graphique : importance accordée à l'environnement selon l'âge
ggplot(data_ESS_analyse, aes(x = groupe_age, fill = impenv_fac)) +
  geom_bar(position = "fill", width = 0.7) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "RdYlBu", direction = 1, na.translate = FALSE) +
  labs(title = "Importance accordée à l'environnement selon la tranche d'âge (France)",
       x = "Tranche d'âge",
       y = "Proportion des répondants",
       fill = "Importance (1 à 6)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(face = "bold", hjust = 0.5)) # Titre en gras et centré, comme les autres graphiques

# Chiffres utilisés dans le texte
print(cor_spearman_age)
round(100 * prop.table(table(repondants$impenv >= 5, repondants$groupe_age), 2), 1) # Part des réponses 5 ou 6 par tranche d'âge

# ---- Figure 4 et tableau 3 – Attachement à l’environnement selon le diplôme ----
couleurs_etudes <- c("#FCE4EC", "#F4B6C2", "#E88A9A", "#D66B7B", "#A63D57", "#70263D")
noms_etudes <- c("Sans diplôme", "Brevet", "Bac", "Bac+2/3", "Bac+5", "Supérieur à Bac+5")

# Distribution de l'importance accordée à l'environnement selon le niveau d'études
boxplot(impenv ~ niv_etude,
        data = data_ESS_analyse,
        main = "Distribution de l'importance accordée à l'environnement selon le niveau d'étude",
        xlab = "Niveau d'étude",
        ylab = "Importance (1 à 6)",
        col = couleurs_etudes,
        names = noms_etudes,
        las = 1,
        cex.axis = 0.8)
moyennes_etudes <- tapply(data_ESS_analyse$impenv, data_ESS_analyse$niv_etude, mean, na.rm = TRUE)
points(1:length(moyennes_etudes), moyennes_etudes, col = "red", pch = 16, lwd = 2)
legend("bottomleft", legend = "Moyenne", col = "red", pch = 16, bg = "white")
# Graphique : importance selon le niveau d'études
ggplot(subset(data_ESS_analyse, !is.na(niv_etude) & !is.na(impenv_fac)),
       aes(x = niv_etude, fill = impenv_fac)) +
  geom_bar(position = "fill", width = 0.7) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "RdYlBu", direction = 1, na.translate = FALSE) +
  labs(title = "Importance accordée à l'environnement selon le niveau d'études (France)",
       x = "Niveau d'étude", y = "Proportion des répondants",
       fill = "Importance (1 à 6)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(face = "bold", hjust = 0.5)) # Titre en gras et centré, comme les autres graphiques

print(moyennes_etudes) # Moyenne par niveau d'études (tableau 3)

# Corrélation de Spearman
cor_spearman_etudes <- cor.test(data_ESS_analyse$impenv, data_ESS_analyse$edlvdfr, method = "spearman")

# Chiffres utilisés dans le texte
print(cor_spearman_etudes)
repondants_etudes <- repondants[!is.na(repondants$niv_etude), ]
nrow(repondants_etudes) # Nombre de répondants
table(repondants_etudes$niv_etude) # Effectif de chaque niveau d'études
round(100 * prop.table(table(repondants_etudes$impenv >= 5, repondants_etudes$niv_etude), 2), 1) # Part des réponses 5 ou 6
round(100 * prop.table(table(repondants_etudes$impenv == 6, repondants_etudes$niv_etude), 2), 1) # Part de la réponse 6

# ---- Figure 5 et tableau 4 – Position politique selon l’attachement à l’environnement ----
# Corrélation de Spearman
cor_spearman_pol <- cor.test(data_ESS_analyse$lrscale, data_ESS_analyse$impenv, method = "spearman")

# Graphique : positionnement politique selon l'importance accordée à l'environnement
boxplot(lrscale ~ impenv,
        data = data_ESS_analyse,
        col = "lightblue",
        main = "Positionnement gauche-droite selon l'importance accordée à l'environnement (France)",
        xlab = "Importance accordée à l'environnement (1 - Pas du tout / 6 - Tout à fait)",
        ylab = "Échelle gauche (0) - droite (10)")
abline(h = 5, lty = 2, lwd = 1.5, col = "gray30")
moyennes_lr <- tapply(data_ESS_analyse$lrscale, data_ESS_analyse$impenv, mean, na.rm = TRUE)
print(moyennes_lr)
points(seq_along(moyennes_lr), moyennes_lr, pch = 16, col = "red", cex = 1.4)
legend("bottomleft", legend = c("Position moyenne (0-10)", "Centre de l'échelle (5)"),
       pch = c(16, NA), lty = c(NA, 2), lwd = c(NA, 1.5),
       col = c("red", "gray30"), cex = 0.8, bg = "white")

# Regroupement en blocs politiques
data_ESS_analyse$bloc_pol <- cut(data_ESS_analyse$lrscale, breaks = c(-Inf, 3, 6, 10),
                                 labels = c("Gauche (0-3)", "Centre (4-6)", "Droite (7-10)"))

# Graphique : importance accordée à l'environnement selon le positionnement politique
ggplot(data_ESS_analyse[!is.na(data_ESS_analyse$bloc_pol) & !is.na(data_ESS_analyse$impenv_fac), ],
       aes(x = bloc_pol, fill = impenv_fac)) +
  geom_bar(position = "fill", width = 0.7) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "RdBu", direction = 1, na.translate = FALSE) +
  labs(title = "Importance accordée à l'environnement selon le positionnement politique (France)",
       x = "Positionnement politique",
       y = "Proportion des répondants",
       fill = "Importance (1 à 6)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(face = "bold", hjust = 0.5)) # Titre en gras et centré, comme les autres graphiques

# Chiffres utilisés dans le texte
print(cor_spearman_pol)
repondants <- data_ESS_analyse[!is.na(data_ESS_analyse$impenv), ]
sans_position <- repondants[is.na(repondants$lrscale), ] # Ceux qui ne se placent pas sur l'échelle
autres <- repondants[!is.na(repondants$lrscale), ]
nrow(sans_position) # Nombre de sans position
round(100 * nrow(sans_position) / nrow(repondants), 1) # Part des sans position
nrow(autres) # Nombre de répondants qui se placent sur l'échelle

# On compare les sans position aux autres : âge moyen, réponses 5 ou 6, femmes (gndr = 2)
round(c(mean(sans_position$agea), mean(autres$agea)), 1)
round(100 * c(mean(sans_position$impenv >= 5), mean(autres$impenv >= 5)), 1)
round(100 * c(mean(sans_position$gndr == 2), mean(autres$gndr == 2)), 1)
# Part sans diplôme au-dessus du bac (modalités 1 à 11), parmi ceux qui ont répondu
round(100 * c(mean(sans_position$edlvdfr[sans_position$edlvdfr <= 26] <= 11, na.rm = TRUE),
              mean(autres$edlvdfr[autres$edlvdfr <= 26] <= 11, na.rm = TRUE)), 1)
# Part dans les déciles de revenu 1 à 3, parmi ceux qui déclarent leur revenu
round(100 * c(mean(sans_position$hinctnta[sans_position$hinctnta <= 10] <= 3),
              mean(autres$hinctnta[autres$hinctnta <= 10] <= 3)), 1)

# Réponses 5 ou 6 et réponse 6 dans chaque bloc politique, puis écarts entre la gauche et la droite
part_5_6 <- 100 * prop.table(table(autres$impenv >= 5, autres$bloc_pol), 2)["TRUE", ]
part_6 <- 100 * prop.table(table(autres$impenv == 6, autres$bloc_pol), 2)["TRUE", ]
round(part_5_6, 1)
round(part_6, 1)
round(part_5_6["Gauche (0-3)"] - part_5_6["Droite (7-10)"], 1)
round(part_6["Gauche (0-3)"] - part_6["Droite (7-10)"], 1)
