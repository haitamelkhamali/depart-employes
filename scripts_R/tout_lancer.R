# Lance les six parties, puis enregistre les figures (figures/)
# et les tableaux de résultats (resultats/). Durée : 3 à 5 minutes.
#
# 1. Session > Set Working Directory > To Source File Location
# 2. install.packages(c("glmnet", "randomForest", "gbm")) une fois
# 3. Tout sélectionner (Ctrl + A), puis lancer (Ctrl + Entrée)

dir.create("../figures", showWarnings = FALSE)
dir.create("../resultats", showWarnings = FALSE)

# Une image par figure, dans l'ordre des numéros de la présentation
png("../figures/figure_%02d.png", width = 1600, height = 1300,
    res = 200)
parties <- c("1_donnees_et_facteurs.R", "2_correlations_et_acp.R",
             "3_modeles.R", "4_variables_sensibles.R",
             "5_segmentation.R", "6_resultats_detailles.R")
for (partie in parties) {
  source(partie, echo = TRUE, encoding = "UTF-8",
         max.deparse.length = Inf)
}
dev.off()

# Fichiers au format français : point-virgule et virgule décimale,
# pour s'ouvrir directement dans Excel
enregistrer <- function(x, nom) {
  f <- file(file.path("..", "resultats", nom), "w",
            encoding = "UTF-8")
  cat("\ufeff", file = f)
  write.csv2(x, f, row.names = FALSE)
  close(f)
}
en_table <- function(m, titre) {
  t <- data.frame(rownames(m), m, check.names = FALSE)
  names(t)[1] <- titre
  t
}

# Taux de départ (slide 6)
taux <- function(variable, groupe) {
  data.frame(Variable = variable, Groupe = levels(factor(groupe)),
             Employes = as.vector(table(groupe)),
             Departs = as.vector(tapply(y, groupe, sum)),
             Taux = round(100 * as.vector(tapply(y, groupe, mean)), 1))
}
enregistrer(rbind(taux("OverTime", hr$OverTime),
                  taux("MonthlyIncome, quartiles", salaire),
                  taux("YearsAtCompany, années", anciennete),
                  taux("JobSatisfaction", hr$JobSatisfaction)),
            "taux_de_depart.csv")

# Corrélations, VIF et ACP (slides 7 et 8)
R <- cor(num)
enregistrer(en_table(round(R, 3), "Variable"),
            "matrice_correlation.csv")
enregistrer(data.frame(Variable = names(sort(-vif)),
                       VIF = round(sort(vif, decreasing = TRUE), 2)),
            "vif.csv")
enregistrer(data.frame(Composante = 1:10,
                       Valeur_propre = round(acp$sdev^2, 3),
                       Part = round(100 * acp$sdev^2 / 10, 1),
                       Cumul = round(cumul, 1)),
            "acp_valeurs_propres.csv")
enregistrer(en_table(round(acp$rotation, 3), "Variable"),
            "acp_poids.csv")
enregistrer(en_table(round(cor(num[, gardees], acp$x[, 1:3]), 2),
                     "Variable"), "acp_correlations.csv")
enregistrer(data.frame(Variable = names(lien),
                       Correlation_max = round(lien, 4),
                       Dans_ACP = ifelse(lien >= 0.3, "Oui", "Non")
                       )[order(-lien), ], "acp_choix_variables.csv")

# Modèles (slides 10 à 17)
a <- t(sapply(modeles, function(q) mesures(0.5, q)))
b <- t(sapply(modeles, function(q) mesures(mean(y), q)))
colnames(a) <- paste0(colnames(a), "_050")
colnames(b) <- paste0(colnames(b), "_016")
enregistrer(en_table(cbind(AUC = round(sapply(modeles, auc), 3),
                           Ecart_type = round(apply(auc_blocs, 2, sd), 3),
                           round(a, 1), round(b, 1)), "Modele"),
            "comparaison_modeles.csv")
enregistrer(data.frame(Bloc = 1:10, round(auc_blocs, 3)), "auc_par_bloc.csv")
coefs <- summary(complet)$coefficients
enregistrer(en_table(cbind(beta = round(coefs[, 1], 4),
                           OR = round(exp(coefs[, 1]), 3),
                           z = round(coefs[, 3], 2),
                           p = signif(coefs[, 4], 3)), "Terme"),
            "coefficients_logistique.csv")
enregistrer(data.frame(Variable = names(sort(-imp)),
                       Importance = round(sort(imp, decreasing = TRUE), 1)),
            "importance_foret.csv")
enregistrer(en_table(round(cbind(ecart, Perte = ecart[, 1] - ecart[, 2]),
                           3), "Modele"), "variables_sensibles.csv")

# Segmentation (slides 18 et 19)
enregistrer(data.frame(K = nb, Stabilite = round(stab, 3),
                       Silhouette = round(silh, 3)), "choix_K.csv")
moyennes <- aggregate(num, list(Profil = profil), mean)
moyennes[, -1] <- round(moyennes[, -1], 2)
heures <- round(100 * tapply(y, list(profil, hr$OverTime), mean), 1)
enregistrer(data.frame(moyennes["Profil"],
                       Employes = as.vector(table(profil)),
                       Departs = as.vector(tapply(y, profil, sum)),
                       Taux = as.vector(round(100 * tapply(y, profil, mean), 1)),
                       Taux_sans_heures_sup = heures[, "No"],
                       Taux_avec_heures_sup = heures[, "Yes"],
                       moyennes[, -1]), "profils.csv")

# Une ligne par employé : bloc, probabilités prédites et profil
enregistrer(data.frame(EmployeeNumber = read.csv(fichier)$EmployeeNumber,
                       Attrition = hr$Attrition, Bloc = bloc,
                       round(as.data.frame(modeles), 4),
                       Profil = profil), "predictions_par_employe.csv")

# Versions utilisées
sink("../resultats/versions.txt")
print(sessionInfo())
sink()
