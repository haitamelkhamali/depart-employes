# Partie 1 : données et facteurs de départ (slides 5, 6 et 10)

source("0_preparation.R", encoding = "UTF-8")

# Description des données (slides 5 et 10) -----------------------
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
