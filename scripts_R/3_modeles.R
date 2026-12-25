# Partie 3 : les six familles de modèles (slides 12 à 25)

source("0_preparation.R", encoding = "UTF-8")

# Régression logistique (slide 12) -------------------------------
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

# Ridge et Lasso (slide 12) --------------------------------------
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

# LDA et QDA (slide 14) ------------------------------------------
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

# KNN (slide 16) -------------------------------------------------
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

# Arbre de décision (slide 18) -----------------------------------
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

# Forêt aléatoire (slide 20) -------------------------------------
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

# Boosting (slide 22) --------------------------------------------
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

# Comparaison (slide 24) -----------------------------------------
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
