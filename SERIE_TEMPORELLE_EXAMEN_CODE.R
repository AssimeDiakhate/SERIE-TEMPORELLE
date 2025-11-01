# Projet de Séries Temporelles - Script complet

# Partie 1 : Décomposition de la série et étude de la tendance

# Chargez les bibliothèques
library(forecast)
library(tseries)
library(ggplot2)
library(TTR)
library(readxl)

# 1.1. Chargement et exploration des données

donnees <- read_excel("C:/Users/hp/Desktop/HASS/HASS/SERIES_TEMPORELLES/PROJET/Base_Production_Electrique.xlsx")

# Affichez les premières lignes pour vérifier le chargement

print("Premières lignes des données :")
print(head(donnees))

summary(donnees)
str(donnees)

# Nettoyer et convertir la colonne PRODUCTION en numérique

donnees$PRODUCTION <- gsub(",", ".", donnees$PRODUCTION)
donnees$PRODUCTION <- as.numeric(donnees$PRODUCTION)

# Convertissez la colonne DATE en un format de date

donnees$DATE <- as.Date(donnees$DATE, format = "%Y-%m-%d")

# Créez une série temporelle (ts)

serie_temporelle <- ts(donnees$PRODUCTION, start = c(1985, 1), frequency = 12)

# Tracez la série pour une première visualisation

plot(serie_temporelle, main = "Production électrique mensuelle (1985-2018)",
     ylab = "Production", xlab = "Année")

# Décomposition de la série en tendance, saisonnalité et résidu

decomp <- stl(serie_temporelle, s.window = "periodic")

# Tracez la décomposition

plot(decomp)

# Ajustement de la tendance

temps <- 1:length(serie_temporelle)
modele_simple <- lm(serie_temporelle ~ temps)
print("Résumé du modèle linéaire simple :")
print(summary(modele_simple))

temps_carre <- temps^2
modele_multiple <- lm(serie_temporelle ~ temps + temps_carre)
print("Résumé du modèle linéaire multiple :")
print(summary(modele_multiple))

# Comparaison des deux modèles

aic_simple <- AIC(modele_simple)
aic_multiple <- AIC(modele_multiple)
print(paste("AIC du modèle simple :", aic_simple))
print(paste("AIC du modèle multiple :", aic_multiple))

# Un AIC plus faible indique un meilleur modèle.

# Visualisation des modèles de tendance

plot(serie_temporelle, main = "Série et ajustement de la tendance",
     ylab = "Production", xlab = "Année")
lines(ts(fitted(modele_simple), start = c(1985, 1), frequency = 12), col = "red", lwd = 2, lty = 2)
lines(ts(fitted(modele_multiple), start = c(1985, 1), frequency = 12), col = "blue", lwd = 2, lty = 3)
legend("topleft", legend = c("Série originale", "Tendance simple", "Tendance multiple"),
       col = c("black", "red", "blue"), lwd = 2, lty = c(1, 2, 3))

# 2. Étude de la saisonnalité



# Visualisation de la composante saisonnière
seasonal_component <- decomp$time.series[, "seasonal"]
plot(seasonal_component, main = "Composante saisonnière de la production électrique",
     ylab = "Variation saisonnière", xlab = "Temps")

# Graphique saisonnier avec ggseasonplot
ggseasonplot(serie_temporelle, main = "Seasonal Plot de la production électrique")


# Calcul des coefficients saisonniers moyens
saison_moyenne <- matrix(seasonal_component[1:12], ncol = 1)
rownames(saison_moyenne) <- month.abb
colnames(saison_moyenne) <- "Coefficient saisonnier"
print(saison_moyenne)

# Test de significativité de la saisonnalité
saison_test <- friedman.test(matrix(serie_temporelle, ncol = 12, byrow = TRUE))
print(saison_test)

# Créez des boxplots pour chaque mois

mois <- factor(format(donnees$DATE, "%B"), levels = month.name)
boxplot(donnees$PRODUCTION ~ mois, main = "Boxplots de la production par mois",
        xlab = "Mois", ylab = "Production électrique", las = 2,
        cex.names = 0.7)

# 3. Modélisation par la méthodologie de Box & Jenkins (ARIMA)

# Vérifier la stationnarité avec le test de Dickey-Fuller
# Une p-value inférieure à 0.05 suggère que la série est stationnaire

serie_adf <- adf.test(serie_temporelle)
print("Test de Dickey-Fuller :")
print(serie_adf)

# Identifier les ordres p, d, q, P, D, Q
# Graphiques ACF et PACF de la série
# On les applique directement sur la série_temporelle car elle est stationnaire

acf(serie_temporelle, main = "ACF de la série temporelle")
pacf(serie_temporelle, main = "PACF de la série temporelle")

# Utilisation de auto.arima pour trouver le meilleur modèle

modele_arima <- auto.arima(serie_temporelle)
print("Meilleur modèle ARIMA trouvé par auto.arima :")
print(summary(modele_arima))

# 4. Validation par apprentissage

# Division de la série en base d'apprentissage (85%) et de test (15%)

taille_entrainement <- round(length(serie_temporelle) * 0.85)
base_apprentissage <- window(serie_temporelle, end = time(serie_temporelle)[taille_entrainement])
base_test <- window(serie_temporelle, start = time(serie_temporelle)[taille_entrainement + 1])

# Ajuster le modèle sur la base d'apprentissage

modele_apprentissage <- auto.arima(base_apprentissage)
previsions_test <- forecast(modele_apprentissage, h = length(base_test))

# Évaluer la qualité prédictive

print("Évaluation des performances du modèle sur la base de test :")
accuracy(previsions_test, base_test)

# 5. Prévision par ARIMA

# Prévision pour 1 an (12 mois)

prevision_1an <- forecast(modele_arima, h = 12)
plot(prevision_1an, main = "Prévision ARIMA pour 1 an", xlab = "Année", ylab = "Production")
lines(serie_temporelle)

# Prévision pour 3 ans (36 mois)

prevision_3ans <- forecast(modele_arima, h = 36)
plot(prevision_3ans, main = "Prévision ARIMA pour 3 ans", xlab = "Année", ylab = "Production")
lines(serie_temporelle)

# 6. Prévision par lissage exponentiel

# Modèle de lissage exponentiel (Holt-Winters pour la tendance et la saisonnalité)

modele_lissage <- HoltWinters(serie_temporelle)

# Prévision pour 1 an

prevision_lissage_1an <- forecast(modele_lissage, h = 12)

# Prévision pour 3 ans

prevision_lissage_3ans <- forecast(modele_lissage, h = 36)

# Comparaison graphique des prévisions

# Graphique pour 1 an

plot(prevision_1an, main = "Comparaison des prévisions pour 1 an",
     xlab = "Année", ylab = "Production")
lines(prevision_lissage_1an$mean, col = "red", lty = 2)
legend("topleft", legend = c("ARIMA", "Lissage exponentiel"),
       col = c("blue", "red"), lty = c(1, 2))

# Graphique pour 3 ans

plot(prevision_3ans, main = "Comparaison des prévisions pour 3 ans",
     xlab = "Année", ylab = "Production")
lines(prevision_lissage_3ans$mean, col = "red", lty = 2)
legend("topleft", legend = c("ARIMA", "Lissage exponentiel"),
       col = c("blue", "red"), lty = c(1, 2))

