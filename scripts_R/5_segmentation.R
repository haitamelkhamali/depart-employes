# Partie 5 : segmentation en profils types (slides 18 et 19)

source("0_preparation.R", encoding = "UTF-8")

# Segmentation : choisir le nombre de profils (slide 18) ---------
# k-means sur les 3 composantes de l'ACP.
# La réponse Attrition n'est pas utilisée pour former les groupes.
library(cluster)
R <- cor(num)
gardees <- names(num)[apply(abs(R - diag(23)), 1, max) >= 0.3]
acp <- prcomp(num[, gardees], scale. = TRUE)
scores <- acp$x[, 1:3]
segmenter <- function(K, lignes = 1:1470) {
  kmeans(scores[lignes, ], K, nstart = 50, iter.max = 100)$cluster
}

# Indice de Rand ajusté : 1 si deux découpages sont identiques,
# 0 s'ils ne se ressemblent pas plus que par hasard
rand <- function(a, b) {
  t <- table(a, b)
  paires <- function(n) sum(choose(n, 2))
  attendu <- paires(rowSums(t)) * paires(colSums(t)) /
    choose(sum(t), 2)
  (paires(t) - attendu) /
    ((paires(rowSums(t)) + paires(colSums(t))) / 2 - attendu)
}

# Stabilité : on refait les groupes 50 fois sur 80 % des employés
stabilite <- function(K) {
  reference <- segmenter(K)
  mean(replicate(50, {
    s <- sample(1470, 1176)
    rand(reference[s], segmenter(K, s))
  }))
}
set.seed(2026)
nb <- 2:7
stab <- sapply(nb, stabilite)
round(stab, 3)
# 0.952  0.973  0.988  0.995  0.911  0.978

# Silhouette : 1 si les groupes sont bien séparés, 0 sinon
d <- dist(scores)
silh <- sapply(nb, function(K) {
  set.seed(2026)
  mean(silhouette(segmenter(K), d)[, 3])
})
round(silh, 2)
# 0.40  0.43  0.41  0.44  0.37  0.38

# Figure 20 : silhouette selon K
plot(nb, silh, type = "b", main = "Silhouette selon K",
     xlab = "K, nombre de profils", ylab = "Silhouette moyenne")

# Profils types (slide 19) ---------------------------------------
set.seed(2026)
groupe <- segmenter(5)
# Les profils sont numérotés du plus grand au plus petit
ordre <- order(-table(groupe))
noms <- c("Récents", "Installés", "Mieux notés", "Fidèles",
          "Expérimentés")
profil <- factor(match(groupe, ordre), labels = noms)

# Figure 21 : taux de départ par profil
par(mar = c(4, 8, 3, 1))
barplot(rev(100 * tapply(y, profil, mean)), horiz = TRUE,
        las = 1, xlim = c(0, 35), xlab = "Taux de départ (%)",
        main = "Taux de départ par profil")
abline(v = 16.1, lty = 2)
par(mar = c(5, 4, 4, 2))

table(profil)
round(100 * tapply(y, profil, mean), 1)
description <- c("Age", "MonthlyIncome", "JobLevel",
                 "TotalWorkingYears", "YearsAtCompany",
                 "YearsInCurrentRole", "PercentSalaryHike",
                 "PerformanceRating")
round(aggregate(num[, description], list(Profil = profil), mean)[, -1], 1)
chisq.test(table(profil, y))

# Heures supplémentaires dans chaque profil, en %
round(100 * tapply(y, list(profil, hr$OverTime), mean), 1)
table(profil, hr$OverTime)

# Contrôle : une classification hiérarchique donne-t-elle
# les mêmes groupes ?
cah <- cutree(hclust(d, "ward.D2"), 5)
round(rand(profil, cah), 2)
