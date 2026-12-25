# Partie 6 : résultats détaillés (slides 9 à 18 et leurs suites)
# Ce script réutilise les parties 3 et 5 : il les lance si elles
# ne l'ont pas encore été.

if (!exists("modeles")) source("3_modeles.R", encoding = "UTF-8")
if (!exists("profil")) source("5_segmentation.R", encoding = "UTF-8")

# Départs dans chaque bloc (slide 9 suite)
# Figure 22 : la validation croisée est stratifiée
barplot(table(bloc[y == 1]), main = "Départs par bloc",
        xlab = "Bloc", ylab = "Nombre de départs")

# Résultats de chaque modèle (slides 10 à 15)
# Courbe ROC, avec les seuils 0.50 et 0.161
courbe_roc <- function(q) {
  plot(0:1, 0:1, type = "l", lty = 2, main = "Courbe ROC",
       xlab = "Taux de faux positifs", ylab = "Rappel")
  roc(q)
  for (s in c(0.5, mean(y))) {
    fp <- mean(q[y == 0] >= s); vp <- mean(q[y == 1] >= s)
    points(fp, vp, pch = 19)
    text(fp, vp, sprintf("%.2f", s), pos = 4)
  }
}
# Probabilités prédites, selon que l'employé est resté ou parti
boites <- function(q) {
  boxplot(100 * q ~ hr$Attrition, main = "Probabilité prédite",
          xlab = "Attrition", ylab = "Probabilité (%)")
  abline(h = 16.1, lty = 2)
}
# Figures 23 à 34 : deux figures par modèle
for (m in c("Logistique", "LDA", "KNN", "Arbre", "Foret",
            "Boosting")) {
  courbe_roc(modeles[[m]])
  boites(modeles[[m]])
}
# Médiane des probabilités prédites, en %
medianes <- sapply(modeles, function(q) 100 * tapply(q, hr$Attrition, median))
round(medianes, 1)

# Effets de la régression logistique (slide 10 suite)
# Figure 35 : un effet est net si |z| dépasse 1.96
z <- abs(summary(complet)$coefficients[-1, "z value"])
par(mar = c(5, 15, 4, 2))
barplot(tail(sort(z), 8), horiz = TRUE, las = 1,
        main = "Effets les plus nets", xlab = "|z|")
abline(v = 1.96, lty = 2)
par(mar = c(5, 4, 4, 2))

# Comparaison détaillée (slide 16 suite)
# Figure 36 : trois courbes ROC
plot(0:1, 0:1, type = "n", main = "Courbes ROC",
     xlab = "Taux de faux positifs", ylab = "Rappel")
roc(p_boosting, lty = 1); roc(p, lty = 2); roc(p_arbre, lty = 3)
legend("bottomright", c("Boosting", "Logistique", "Arbre"), lty = 1:3)
# Figure 37 : AUC dans chacun des 10 blocs
sept <- c("Arbre", "QDA24", "KNN", "Foret", "LDA", "Logistique",
          "Boosting")
par(mar = c(5, 7, 4, 2))
boxplot(auc_blocs[, sept], horizontal = TRUE, las = 1,
        main = "AUC dans les 10 blocs", xlab = "AUC")
par(mar = c(5, 4, 4, 2))
round(apply(auc_blocs[, sept], 2, range), 2)

# Segmentation détaillée (slides 18 et 18 suite)
# Figure 38 : stabilité selon K
plot(nb, stab, type = "b", main = "Stabilité selon K",
     xlab = "K, nombre de profils", ylab = "Rand ajusté")
# Figure 39 : les profils sur les deux premières composantes
# (le signe d'une composante est arbitraire, on l'inverse)
plot(-scores[, 1], -scores[, 2], pch = as.integer(profil), cex = 0.7,
     ylim = c(-2, 7), main = "Employés et profils",
     xlab = "Composante 1 : carrière",
     ylab = "Composante 2 : performance")
legend("topright", levels(profil), pch = 1:5, cex = 0.9)
