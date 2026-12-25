# Préparation : données, validation croisée et fonctions communes
# Les autres scripts appellent celui-ci en premier.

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
