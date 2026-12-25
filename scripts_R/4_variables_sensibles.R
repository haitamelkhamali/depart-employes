# Partie 4 : modèles sans âge, sexe ni état civil (slide 26)
# Ce script réutilise les modèles de la partie 3 : il la lance
# si elle ne l'a pas encore été.

if (!exists("modeles")) source("3_modeles.R", encoding = "UTF-8")

# Sans les variables sensibles (slide 26) ------------------------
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
