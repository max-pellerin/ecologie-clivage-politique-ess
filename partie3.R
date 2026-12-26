# Partie 3 – Le clivage politique résiste-t-il ?

# ---- Préparation des données ----
data_path <- "data/ESS9e03_3.csv"
data_ESS <- read.csv(data_path, header = TRUE, sep = ",", dec = ".", encoding = "UTF-8")

# On met les non-réponses en NA pour chaque variable
# Environnement : on inverse l'échelle pour que 6 = très attaché
data_ESS_environnement <- data_ESS$impenv
data_ESS_environnement[data_ESS$impenv > 6] <- NA
data_ESS_environnement_inverse <- 7 - data_ESS_environnement

# Position politique : de 0 (gauche) à 10 (droite)
data_ESS_politique <- data_ESS$lrscale
data_ESS_politique[data_ESS$lrscale > 10] <- NA

# Nombre d'années d'études (une personne déclare 43 ans, on la garde)
data_ESS_etudes <- data_ESS$eduyrs
data_ESS_etudes[data_ESS$eduyrs > 76] <- NA

# Revenu : décile du revenu du ménage, de 1 à 10
data_ESS_revenu <- data_ESS$hinctnta
data_ESS_revenu[data_ESS$hinctnta > 10] <- NA

# Âge en années
data_ESS_age <- data_ESS$agea
data_ESS_age[data_ESS$agea > 300] <- NA

# On regroupe les variables et on garde la France
data_ESS_bis <- data.frame(environnement = data_ESS_environnement_inverse, politique = data_ESS_politique,
                           etudes = data_ESS_etudes, revenu = data_ESS_revenu, age = data_ESS_age,
                           cntry = data_ESS$cntry)
data_ESS_bis <- data_ESS_bis[data_ESS_bis$cntry == "FR", ]

# On garde seulement les personnes qui ont répondu aux 5 questions,
# pour que tous les calculs portent sur les mêmes personnes
sans_NA <- data_ESS_bis[!is.na(data_ESS_bis$environnement) & !is.na(data_ESS_bis$politique) &
                          !is.na(data_ESS_bis$etudes) & !is.na(data_ESS_bis$revenu) &
                          !is.na(data_ESS_bis$age), ]
nrow(data_ESS_bis)
nrow(sans_NA)

# Âge : coupure à 62 ans (âge légal de départ à la retraite en 2018)
sans_NA$tranche_age <- cut(sans_NA$age, breaks = c(-Inf, 34, 61, Inf),
                           labels = c("15-34 ans", "35-61 ans", "62 ans et plus"), right = TRUE)
# Revenu : déciles 1 à 3, 4 à 7 et 8 à 10
sans_NA$tranche_revenu <- cut(sans_NA$revenu, breaks = c(0, 3, 7, 10),
                              labels = c("Revenus modestes", "Revenus moyens", "Revenus aisés"), right = TRUE)
# Lien entre années d'études et diplôme (Spearman)
francais_etudes <- data_ESS[data_ESS$cntry == "FR" & data_ESS$eduyrs <= 76 & data_ESS$edlvdfr <= 26, ]
cor.test(francais_etudes$eduyrs, francais_etudes$edlvdfr, method = "spearman")
# Études : coupure au bac (12 ans) et à la licence (15 ans)
sans_NA$tranche_etudes <- cut(sans_NA$etudes, breaks = c(-1, 12, 15, 43),
                              labels = c("Études courtes", "Études moyennes", "Études longues"), right = TRUE)

# ---- Figure 6 – Corrélation entre position politique et attachement à l’environnement, par groupe ----
# Corrélation entre environnement et position politique dans chaque tranche d'âge
groupe_15_34_ans      <- sans_NA[sans_NA$tranche_age == "15-34 ans", ]
groupe_35_61_ans      <- sans_NA[sans_NA$tranche_age == "35-61 ans", ]
groupe_62_ans_et_plus <- sans_NA[sans_NA$tranche_age == "62 ans et plus", ]
correlation_15_34_ans      <- cor(groupe_15_34_ans$environnement, groupe_15_34_ans$politique)
correlation_35_61_ans      <- cor(groupe_35_61_ans$environnement, groupe_35_61_ans$politique)
correlation_62_ans_et_plus <- cor(groupe_62_ans_et_plus$environnement, groupe_62_ans_et_plus$politique)
print(correlation_15_34_ans)
print(correlation_35_61_ans)
print(correlation_62_ans_et_plus)

# Par tranche de revenu
groupe_revenus_modestes <- sans_NA[sans_NA$tranche_revenu == "Revenus modestes", ]
groupe_revenus_moyens   <- sans_NA[sans_NA$tranche_revenu == "Revenus moyens", ]
groupe_revenus_aises    <- sans_NA[sans_NA$tranche_revenu == "Revenus aisés", ]
correlation_revenus_modestes <- cor(groupe_revenus_modestes$environnement, groupe_revenus_modestes$politique)
correlation_revenus_moyens   <- cor(groupe_revenus_moyens$environnement, groupe_revenus_moyens$politique)
correlation_revenus_aises    <- cor(groupe_revenus_aises$environnement, groupe_revenus_aises$politique)
print(correlation_revenus_modestes)
print(correlation_revenus_moyens)
print(correlation_revenus_aises)

# Par tranche d'études
groupe_etudes_courtes  <- sans_NA[sans_NA$tranche_etudes == "Études courtes", ]
groupe_etudes_moyennes <- sans_NA[sans_NA$tranche_etudes == "Études moyennes", ]
groupe_etudes_longues  <- sans_NA[sans_NA$tranche_etudes == "Études longues", ]
correlation_etudes_courtes  <- cor(groupe_etudes_courtes$environnement, groupe_etudes_courtes$politique)
correlation_etudes_moyennes <- cor(groupe_etudes_moyennes$environnement, groupe_etudes_moyennes$politique)
correlation_etudes_longues  <- cor(groupe_etudes_longues$environnement, groupe_etudes_longues$politique)
print(correlation_etudes_courtes)
print(correlation_etudes_moyennes)
print(correlation_etudes_longues)

# Sur l'ensemble (ligne en pointillés de la figure 6)
correlation_ensemble <- cor(sans_NA$environnement, sans_NA$politique)
print(correlation_ensemble)

# Figure 6 : les 9 corrélations, avec l'effectif de chaque groupe
correlations <- c(correlation_15_34_ans, correlation_35_61_ans, correlation_62_ans_et_plus,
                  correlation_revenus_modestes, correlation_revenus_moyens, correlation_revenus_aises,
                  correlation_etudes_courtes, correlation_etudes_moyennes, correlation_etudes_longues)
effectifs <- c(nrow(groupe_15_34_ans), nrow(groupe_35_61_ans), nrow(groupe_62_ans_et_plus),
               nrow(groupe_revenus_modestes), nrow(groupe_revenus_moyens), nrow(groupe_revenus_aises),
               nrow(groupe_etudes_courtes), nrow(groupe_etudes_moyennes), nrow(groupe_etudes_longues))
noms <- c(levels(sans_NA$tranche_age), levels(sans_NA$tranche_revenu), levels(sans_NA$tranche_etudes))
couleurs_familles <- c("#9ecae1", "#4292c6", "#08519c")

# On agrandit la marge du bas pour les noms des groupes
par(mar = c(9, 5, 4, 1))
barplot(correlations, names.arg = paste0(noms, "\n(n = ", effectifs, ")"),
        main = "Corrélation entre position politique et attachement\nà l'environnement, par groupe",
        col = rep(couleurs_familles, each = 3), las = 2, ylim = c(-0.3, 0),
        ylab = "Coefficient de corrélation")
abline(h = correlation_ensemble, lty = 2)
abline(h = 0)
legend("bottomright", legend = c("Âge", "Revenu", "Études"), fill = couleurs_familles)
par(mar = c(5, 4, 4, 2))

# ---- Tableau 2 – Régressions de l’attachement à l’environnement sur la position politique ----
# Régressions : on ajoute les contrôles un par un, puis ensemble
regression_sans_controle <- lm(environnement ~ politique, data = sans_NA)
regression_age <- lm(environnement ~ politique + age, data = sans_NA)
regression_revenu <- lm(environnement ~ politique + revenu, data = sans_NA)
regression_etudes <- lm(environnement ~ politique + etudes, data = sans_NA)
regression_age_revenu <- lm(environnement ~ politique + age + revenu, data = sans_NA)
regression_age_revenu_etudes <- lm(environnement ~ politique + age + revenu + etudes, data = sans_NA)

# Coefficient (colonne Estimate) et R² pour chaque modèle
print(summary(regression_sans_controle))
print(summary(regression_age))
print(summary(regression_revenu))
print(summary(regression_etudes))
print(summary(regression_age_revenu))
print(summary(regression_age_revenu_etudes))

# Variation du coefficient par rapport au modèle sans contrôle, en %
coefficient_sans_controle <- regression_sans_controle$coefficients["politique"]
round(100 * (regression_age$coefficients["politique"] / coefficient_sans_controle - 1))
round(100 * (regression_revenu$coefficients["politique"] / coefficient_sans_controle - 1))
round(100 * (regression_etudes$coefficients["politique"] / coefficient_sans_controle - 1))
round(100 * (regression_age_revenu$coefficients["politique"] / coefficient_sans_controle - 1))
round(100 * (regression_age_revenu_etudes$coefficients["politique"] / coefficient_sans_controle - 1))
# Écart entre l'extrême gauche (0) et l'extrême droite (10)
round(10 * regression_age_revenu_etudes$coefficients["politique"], 1)
