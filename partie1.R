# Partie 1 – La France et les autres pays européens

# ---- Préparation des données ----
ess <- read.csv("data/ESS9e03_3.csv")
ess <- ess[, c("cntry", "impenv")] # On garde seulement le pays et la variable environnement

# On enlève les non-réponses (7, 8, 9) et on inverse l'échelle pour que 6 = très attaché
ess$impenv[ess$impenv %in% c(7, 8, 9)] <- NA
ess$env <- 7 - ess$impenv

# Les 24 pays de l'UE présents dans l'enquête
noms_pays <- c(AT = "Autriche",  BE = "Belgique",   BG = "Bulgarie",
               CY = "Chypre",    CZ = "Tchéquie",   DE = "Allemagne",
               DK = "Danemark",  EE = "Estonie",    ES = "Espagne",
               FI = "Finlande",  FR = "France",     GB = "Royaume-Uni",
               HR = "Croatie",   HU = "Hongrie",    IE = "Irlande",
               IT = "Italie",    LT = "Lituanie",   LV = "Lettonie",
               NL = "Pays-Bas",  PL = "Pologne",    PT = "Portugal",
               SE = "Suède",     SI = "Slovénie",   SK = "Slovaquie")

# On garde les personnes qui ont répondu, en France et dans l'UE
fr <- ess[ess$cntry == "FR" & !is.na(ess$env), ]
ue <- ess[ess$cntry %in% names(noms_pays) & !is.na(ess$env), ]
n_fr <- nrow(fr)
n_ue <- nrow(ue)
min(table(ue$cntry)) # Nombre de répondants dans le plus petit pays
max(table(ue$cntry)) # et dans le plus grand

# ---- Figure 1 – Répartition des réponses sur l’attachement à l’environnement, en France ----
parts_fr <- 100 * prop.table(table(fr$env)) # Part de chaque réponse en %
round(parts_fr, 1)
round(sum(parts_fr[c("4", "5", "6")]), 1)

barplot(parts_fr,
        main = "Répartition des réponses sur l'attachement à l'environnement,\nen France",
        xlab = "Réponse (1 = ne me ressemble pas du tout, 6 = me ressemble tout à fait)",
        ylab = "Part des répondants (%)",
        col = "#4292c6",
        ylim = c(0, 40)) # On monte l'axe jusqu'à 40 % pour couvrir la réponse 6

# ---- Tableau 1 – Part des personnes très attachées à l’environnement, France et Union européenne ----
# Part des très attachés (réponse 6)
part_fr <- 100 * mean(fr$env == 6)
part_ue <- 100 * mean(ue$env == 6)
ecart <- part_fr - part_ue
round(ecart, 1)

# Marge d'erreur à 95 %
p_fr <- part_fr / 100
p_ue <- part_ue / 100
marge_fr <- 100 * qnorm(0.975) * sqrt(p_fr * (1 - p_fr) / n_fr)
marge_ue <- 100 * qnorm(0.975) * sqrt(p_ue * (1 - p_ue) / n_ue)

tableau1 <- data.frame(
  Territoire          = c("France", "Union européenne (24 pays)"),
  Part_tres_attaches  = round(c(part_fr, part_ue), 1),
  Marge_erreur_points = round(c(marge_fr, marge_ue), 1),
  Repondants          = c(n_fr, n_ue)
)
tableau1

# ---- Figure 2 – Part des personnes très attachées à l’environnement dans les 24 pays de l’Union ----
parts_pays <- 100 * tapply(ue$env == 6, ue$cntry, mean) # Part des très attachés dans chaque pays
parts_pays <- parts_pays[order(parts_pays, decreasing = TRUE)] # On trie du plus attaché au moins attaché
round(parts_pays, 1)
sum(parts_pays >= parts_pays["FR"]) # Rang de la France
round(min(parts_pays), 1)
round(max(parts_pays), 1)

# On met la France en bleu foncé
couleurs <- rep("#9ecae1", length(parts_pays))
couleurs[names(parts_pays) == "FR"] <- "#08519c"
par(mar = c(8, 5, 4, 2)) # On agrandit la marge du bas pour les noms des pays
barplot(parts_pays,
        names.arg = noms_pays[names(parts_pays)],
        las = 2,
        col = couleurs,
        main = "Part des personnes très attachées à l'environnement\ndans les 24 pays de l'Union",
        ylab = "Part des très attachés (%)",
        ylim = c(0, 50)) # On monte l'axe jusqu'à 50 % pour couvrir Chypre (47 %)
abline(h = part_ue, lty = 2) # Moyenne de l'UE en pointillés
legend("topright", legend = "Moyenne de l'UE", lty = 2, bg = "white")
par(mar = c(5, 4, 4, 2))
