# Partie 2 : corrélations et ACP (slides 7, 8 et 8 suite)

source("0_preparation.R", encoding = "UTF-8")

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
