# Prédire le départ des employés : toutes les figures et tous les
# résultats de la présentation
#
# 1. Mettre ce script et le fichier CSV de Kaggle dans un dossier
# 2. Session > Set Working Directory > To Source File Location
# 3. Une seule fois, installer trois packages :
#    install.packages(c("glmnet", "randomForest", "gbm"))
# 4. Tout sélectionner (Ctrl + A), puis lancer (Ctrl + Entrée)
#
# Durée : quatre à cinq minutes. Le résultat attendu est écrit en
# commentaire. Les numéros de slide renvoient à la présentation.

# Données (slide 5) ----------------------------------------------
fichier <- "WA_Fn-UseC_-HR-Employee-Attrition.csv"
if (!file.exists(fichier)) {
  fichier <- file.path("..", "donnees", fichier)
}
hr <- read.csv(fichier, stringsAsFactors = TRUE)
names(hr)[1] <- "Age"
dim(hr)                       # 1470 employés, 35 variables
table(sapply(hr, is.numeric)) # 9 catégorielles, 26 numériques
sum(is.na(hr))                # 0 valeur manquante

# On retire l'identifiant et les trois constantes
hr <- subset(hr, select = -c(EmployeeNumber, EmployeeCount,
                             StandardHours, Over18))
y <- ifelse(hr$Attrition == "Yes", 1, 0)
dim(hr)                       # 30 explicatives + Attrition
table(hr$Attrition)           # 1233 No, 237 Yes
round(100 * mean(y), 1)       # 16.1 % de départs

# Les 23 variables numériques
num <- hr[, sapply(hr, is.numeric)]

# Validation croisée, commune à tous les modèles -----------------
# Validation croisée à 10 blocs, stratifiée sur Attrition
set.seed(2026)
bloc <- numeric(1470)
bloc[y == 0] <- sample(rep(1:10, length.out = 1233))
bloc[y == 1] <- sample(rep(1:10, length.out = 237))

# cv : probabilités prédites sur les mêmes 10 blocs
cv <- function(f) {
  q <- numeric(1470)
  for (k in 1:10) q[bloc == k] <- f(bloc != k, bloc == k)
  q
}
# auc : une égalité entre deux scores compte pour un demi
auc <- function(q) {
  mean(outer(q[y == 1], q[y == 0], ">")) +
    mean(outer(q[y == 1], q[y == 0], "==")) / 2
}
# mesures : rappel, précision et exactitude à un seuil donné
mesures <- function(seuil, q) {
  VP <- sum(q >= seuil & y == 1)
  FP <- sum(q >= seuil & y == 0)
  FN <- sum(q < seuil & y == 1)
  VN <- sum(q < seuil & y == 0)
  c(Rappel = 100 * VP / (VP + FN),
    Precision = 100 * VP / (VP + FP),
    Exactitude = 100 * (VP + VN) / 1470,
    VP = VP, FN = FN, FP = FP, VN = VN)
}

# Description des données (slides 5 et 9) ------------------------
# Extrait du jeu de données (poster)
head(hr[, c("Age", "OverTime", "MonthlyIncome",
            "YearsAtCompany", "Attrition")])

# Figure 1 : variables par thème
themes <- c(Réponse = 1, Techniques = 4, Performance = 1,
            Satisfaction = 4, Conditions = 4, Poste = 4,
            Profil = 5, Ancienneté = 6, Rémunération = 6)
par(mar = c(5, 8, 4, 2))
barplot(themes, horiz = TRUE, las = 1,
        main = "Nombre de variables par thème")
par(mar = c(5, 4, 4, 2))

# Figure 2 : Attrition
barplot(table(hr$Attrition), main = "Attrition",
        ylab = "Nombre d'employés")

# Taux de départ (slide 6) ---------------------------------------
salaire <- cut(hr$MonthlyIncome, quantile(hr$MonthlyIncome),
               include.lowest = TRUE,
               labels = c("Q1", "Q2", "Q3", "Q4"))
anciennete <- cut(hr$YearsAtCompany, c(-1, 2, 5, 10, 40),
                  labels = c("0-2", "3-5", "6-10", ">10"))

# Figure 3 : OverTime
barplot(100 * tapply(y, hr$OverTime, mean),
        main = "OverTime", ylab = "Taux de départ (%)",
        ylim = c(0, 35))
abline(h = 16.1, lty = 2)

# Figure 4 : MonthlyIncome
barplot(100 * tapply(y, salaire, mean),
        main = "MonthlyIncome", ylab = "Taux de départ (%)",
        ylim = c(0, 35))
abline(h = 16.1, lty = 2)

# Figure 5 : YearsAtCompany
barplot(100 * tapply(y, anciennete, mean),
        main = "YearsAtCompany", ylab = "Taux de départ (%)",
        ylim = c(0, 35))
abline(h = 16.1, lty = 2)

# Figure 6 : JobSatisfaction
barplot(100 * tapply(y, hr$JobSatisfaction, mean),
        main = "JobSatisfaction", ylab = "Taux de départ (%)",
        ylim = c(0, 35))
abline(h = 16.1, lty = 2)

# Valeurs des barres, en %
round(100 * tapply(y, hr$OverTime, mean), 1)
# 10.4  30.5
round(100 * tapply(y, salaire, mean), 1)
# 29.3  14.2  10.6  10.3
round(100 * tapply(y, anciennete, mean), 1)
# 29.8  13.8  12.3   8.1
round(100 * tapply(y, hr$JobSatisfaction, mean), 1)
# 22.8  16.4  16.5  11.3

# Tests du khi-deux
chisq.test(table(hr$OverTime, y), correct = FALSE)  # 89.0
chisq.test(table(salaire, y))                       # 65.5
chisq.test(table(anciennete, y))                    # 65.7
chisq.test(table(hr$JobSatisfaction, y))            # 17.5

# Corrélations (slide 7) -----------------------------------------
# Figure 7 : salaire et niveau
boxplot(MonthlyIncome ~ JobLevel, data = hr,
        main = "Salaire et niveau hiérarchique")

# Figure 8 : années dans l'entreprise et le poste
plot(YearsInCurrentRole ~ YearsAtCompany, data = hr,
     main = "Années dans l'entreprise et le poste")

cor(hr$JobLevel, hr$MonthlyIncome)             # 0.95
cor(hr$YearsAtCompany, hr$YearsInCurrentRole)  # 0.76

# Figure 9 : facteur d'inflation de la variance
vif <- diag(solve(cor(num)))
par(mar = c(2, 11, 2, 1))
barplot(tail(sort(vif), 6), horiz = TRUE, las = 1,
        main = "VIF", xlim = c(0, 12))
abline(v = 10, lty = 2)
par(mar = c(5, 4, 4, 2))

round(tail(sort(vif), 6), 1)
# 2.7  2.8  4.6  4.8  10.8 (MonthlyIncome)  11.2 (JobLevel)

# ACP (slides 8 et 8 suite) --------------------------------------
# On garde les variables liées à au moins une autre (|r| >= 0.3) :
# l'ACP ne peut pas résumer des variables sans lien entre elles.
R <- cor(num)
lien <- apply(abs(R - diag(23)), 1, max)
round(sort(lien, decreasing = TRUE), 2)
gardees <- names(num)[lien >= 0.3]
gardees                                  # 10 variables
acp <- prcomp(num[, gardees], scale. = TRUE)
cumul <- 100 * cumsum(acp$sdev^2) / 10

# Figure 10 : valeurs propres
screeplot(acp, npcs = 10, type = "lines",
          main = "Valeurs propres")
title(xlab = "Composante")
abline(h = 1, lty = 2)

# Figure 11 : variance cumulée
plot(cumul, type = "b", main = "Variance cumulée",
     xlab = "Nombre de composantes", ylab = "%")
abline(v = 3, lty = 2)

# Critère de Kaiser : valeurs propres supérieures à 1
round(acp$sdev^2, 2)             # 4.62  1.78  1.52  0.62 ...
sum(acp$sdev^2 > 1)              # 3 composantes
round(cumul[1:4], 1)             # 46.2  64.0  79.2  85.4
round(cor(num[, gardees], acp$x[, 1:3]), 2)

# Avec les 23 variables, il en faudrait 13 pour garder 80 %
which(cumsum(eigen(R)$values) / 23 >= 0.8)[1]

# Figure 12 : matrice de corrélation (slide 8 suite)
# Les 10 variables gardées sont dans le cadre
o <- order(lien < 0.3, -abs(eigen(R)$vectors[, 1]))
M <- R[o, rev(o)]
par(mar = c(1, 11, 11, 1))
image(1:23, 1:23, abs(M), col = gray(20:10 / 20),
      axes = FALSE, xlab = "", ylab = "")
axis(3, 1:23, rownames(M), las = 2, tick = FALSE)
axis(2, 1:23, colnames(M), las = 1, tick = FALSE)
g <- which(abs(M) >= 0.3, arr.ind = TRUE)
text(g, sprintf("%.2f", M[g]), cex = 0.7)
box()
rect(0.5, 13.5, 10.5, 23.5, lwd = 2)
par(mar = c(5, 4, 4, 2))

# Régression logistique (slide 10) -------------------------------
p <- numeric(1470)
for (k in 1:10) {
  modele <- glm(Attrition ~ ., data = hr[bloc != k, ],
                family = binomial)
  p[bloc == k] <- predict(modele, hr[bloc == k, ],
                          type = "response")
}
mean(outer(p[y == 1], p[y == 0], ">"))  # AUC = 0.834

# Figure 13 : courbe ROC
seuils <- seq(0, 1, 0.01)
rappel <- sapply(seuils, function(s) mean(p[y == 1] >= s))
faux_positifs <- sapply(seuils, function(s) mean(p[y == 0] >= s))
plot(faux_positifs, rappel, type = "l", main = "Courbe ROC",
     xlab = "Taux de faux positifs", ylab = "Rappel")
abline(0, 1, lty = 2)

# Écart-type de l'AUC entre les 10 blocs
auc_bloc <- sapply(1:10, function(k) {
  b <- bloc == k
  mean(outer(p[b & y == 1], p[b & y == 0], ">"))
})
round(sd(auc_bloc), 2)        # 0.04

# Seuil de 0.5, puis part de départs (0.161, affichée 0.16)
round(mesures(0.5, p), 1)        # 44.3 71.9 88.2  105 132 41 1192
round(mesures(mean(y), p), 1)    # 74.7 38.4 76.6  177 60 284 949

# Ridge et Lasso (slide 10) --------------------------------------
library(glmnet)
X <- model.matrix(Attrition ~ ., hr)[, -1]
penalise <- function(alpha) {
  set.seed(2026)
  cv(function(a, t) {
    m <- cv.glmnet(X[a, ], y[a], family = "binomial",
                   alpha = alpha, type.measure = "auc")
    predict(m, X[t, ], s = "lambda.min", type = "response")
  })
}
p_ridge <- penalise(0)
p_lasso <- penalise(1)

# LDA et QDA (slide 11) ------------------------------------------
# Avec les 30 variables, QDA ne se calcule pas : métier et
# département sont redondants chez les partants. On garde
# 24 variables, les 23 numériques et OverTime.
library(MASS)
hr24 <- cbind(num, OverTime = as.numeric(hr$OverTime),
              Attrition = hr$Attrition)
adl <- function(f, base) cv(function(a, t) {
  m <- f(Attrition ~ ., data = base[a, ])
  predict(m, base[t, ])$posterior[, 2]
})
p_lda <- adl(lda, hr)
p_lda24 <- adl(lda, hr24)
p_qda24 <- adl(qda, hr24)

# Figure 14 : courbes ROC de LDA et QDA
roc <- function(q, ...) {
  lines(sapply(seuils, function(s) mean(q[y == 0] >= s)),
        sapply(seuils, function(s) mean(q[y == 1] >= s)), ...)
}
plot(0:1, 0:1, type = "n", main = "LDA et QDA, 24 variables",
     xlab = "Taux de faux positifs", ylab = "Rappel")
roc(p_lda24, lty = 1); roc(p_qda24, lty = 2)
legend("bottomright", c("LDA", "QDA"), lty = 1:2)

# KNN (slide 12) -------------------------------------------------
D <- as.matrix(dist(scale(X)))
voisins <- function(i, K) {
  a <- which(bloc != bloc[i])
  mean(y[a[order(D[i, a])[1:K]]])
}
K <- c(1, 5, 10, 20, 50, 100, 150, 200, 300, 400, 500)
auc_K <- sapply(K, function(k) auc(sapply(1:1470, voisins, k)))

# Figure 15 : AUC selon K
plot(K, auc_K, type = "b", main = "AUC selon K",
     xlab = "K, nombre de voisins", ylab = "AUC")
p_knn <- sapply(1:1470, voisins, 300)

# Arbre de décision (slide 13) -----------------------------------
library(rpart)
arbre <- function(cp) cv(function(a, t) {
  m <- rpart(Attrition ~ ., data = hr[a, ], cp = cp)
  predict(m, hr[t, ])[, 2]
})
cps <- c(0.001, 0.002, 0.005, 0.01, 0.02, 0.05)
round(sapply(cps, function(cp) auc(arbre(cp))), 3)
# 0.704  0.700  0.706  0.692  0.666  0.596
p_arbre <- arbre(0.005)

# Figure 16 : les premières coupures de l'arbre
petit <- rpart(Attrition ~ ., data = hr, cp = 0.03)
par(mar = c(1, 1, 4, 1))
plot(petit, uniform = TRUE, margin = 0.2,
     main = "Premières coupures de l'arbre")
text(petit, use.n = TRUE, pretty = 0)  # restés / partis
par(mar = c(5, 4, 4, 2))

# Forêt aléatoire (slide 14) -------------------------------------
library(randomForest)
set.seed(2026)
p_foret <- cv(function(a, t) {
  m <- randomForest(Attrition ~ ., data = hr[a, ],
                    ntree = 500, mtry = 5)
  predict(m, hr[t, ], type = "prob")[, 2]
})

# Figure 17 : importance des variables
set.seed(2026)
foret <- randomForest(Attrition ~ ., data = hr, ntree = 500,
                      mtry = 5, importance = TRUE)
imp <- importance(foret, type = 1)[, 1]
par(mar = c(5, 11, 4, 2))
barplot(tail(sort(imp), 8), horiz = TRUE, las = 1,
        main = "Importance des variables")
par(mar = c(5, 4, 4, 2))

# Boosting (slide 15) --------------------------------------------
library(gbm)
hr01 <- transform(hr, Attrition = y)
B <- c(50, 100, 200, 300, 500, 700, 1000, 1500)
boosting <- function(d, base = hr01) {
  q <- matrix(0, 1470, length(B))
  for (k in 1:10) {
    m <- gbm(Attrition ~ ., "bernoulli", base[bloc != k, ],
             n.trees = 1500, interaction.depth = d,
             shrinkage = 0.05)
    q[bloc == k, ] <- predict(m, base[bloc == k, ], B, "response")
  }
  q
}
set.seed(2026)
b <- lapply(1:3, boosting)
auc_B <- sapply(b, function(q) apply(q, 2, auc))

# Figure 18 : AUC selon le nombre d'arbres
matplot(B, auc_B, type = "l", lty = 1:3, col = 1, ylab = "AUC",
        main = "AUC selon le nombre d'arbres",
        xlab = "B, nombre d'arbres")
legend("bottomright", paste("profondeur", 1:3), lty = 1:3)

p_boosting <- b[[1]][, B == 500]

# Comparaison (slide 16) -----------------------------------------
modeles <- list(Logistique = p, Ridge = p_ridge,
                Lasso = p_lasso, LDA = p_lda, LDA24 = p_lda24,
                QDA24 = p_qda24, KNN = p_knn, Arbre = p_arbre,
                Foret = p_foret, Boosting = p_boosting)
round(sapply(modeles, auc), 3)
# Logistique 0.834  Ridge 0.837  Lasso 0.835  LDA 0.832
# LDA24 0.807  QDA24 0.735  KNN 0.798  Arbre 0.706
# Foret 0.811  Boosting 0.846
# (0.01 d'écart possible selon la version des packages)
round(sapply(modeles, function(q) mesures(0.5, q)), 1)
round(sapply(modeles, function(q) mesures(mean(y), q)), 1)
# NaN : KNN ne donne aucune alerte au seuil de 0.5

# AUC dans chacun des 10 blocs
auc_blocs <- sapply(modeles, function(q) {
  sapply(1:10, function(k) {
    d <- outer(q[bloc == k & y == 1], q[bloc == k & y == 0], "-")
    mean((d > 0) + (d == 0) / 2)
  })
})
round(apply(auc_blocs, 2, sd), 2)          # écarts-types
sum(auc_blocs[, "Boosting"] > auc_blocs[, "Logistique"])  # 7

# Effets significatifs (poster) ----------------------------------
complet <- glm(Attrition ~ ., data = hr, family = binomial)
length(coef(complet)) - 1     # 44 coefficients
effets <- summary(complet)$coefficients[
  c("OverTimeYes", "EnvironmentSatisfaction",
    "JobSatisfaction", "NumCompaniesWorked",
    "BusinessTravelTravel_Frequently", "JobInvolvement"), ]
round(cbind(beta = effets[, 1], OR = exp(effets[, 1]),
            z = effets[, 3]), 2)
# OverTimeYes : beta = 1.98, OR = 7.26, z = 10.2

# Sans les variables sensibles (slide 17) ------------------------
# On réentraîne chaque modèle sans l'âge, le sexe et l'état civil,
# avec les mêmes 10 blocs et les mêmes réglages
sensibles <- c("Age", "Gender", "MaritalStatus")
hr_s <- hr[, !names(hr) %in% sensibles]
X_s <- model.matrix(Attrition ~ ., hr_s)[, -1]

sans <- list()
sans$Logistique <- cv(function(a, t) {
  m <- glm(Attrition ~ ., binomial, hr_s[a, ])
  predict(m, hr_s[t, ], type = "response")
})
sans$LDA <- adl(lda, hr_s)
sans$QDA24 <- adl(qda, hr24[, names(hr24) != "Age"])

D <- as.matrix(dist(scale(X_s)))
sans$KNN <- sapply(1:1470, voisins, 300)

sans$Arbre <- cv(function(a, t) {
  m <- rpart(Attrition ~ ., data = hr_s[a, ], cp = 0.005)
  predict(m, hr_s[t, ])[, 2]
})
set.seed(2026)
sans$Foret <- cv(function(a, t) {
  m <- randomForest(Attrition ~ ., data = hr_s[a, ],
                    ntree = 500, mtry = 5)
  predict(m, hr_s[t, ], type = "prob")[, 2]
})
set.seed(2026)
hr01_s <- transform(hr_s, Attrition = y)
sans$Boosting <- boosting(1, hr01_s)[, B == 500]

# Figure 19 : AUC avec et sans les variables sensibles
ecart <- cbind(Avec = sapply(modeles[names(sans)], auc),
               Sans = sapply(sans, auc))
ecart <- ecart[order(ecart[, "Avec"]), ]
par(mar = c(4, 7, 3, 1))
dotchart(ecart[, "Avec"], pch = 19, xlim = c(0.68, 0.86),
         main = "AUC avec (plein) et sans (vide)", xlab = "AUC")
points(ecart[, "Sans"], 1:7, pch = 1)
par(mar = c(5, 4, 4, 2))
round(cbind(ecart, Perte = ecart[, 1] - ecart[, 2]), 3)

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

# Résultats détaillés (slides 9 à 18 et leurs suites) ------------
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
