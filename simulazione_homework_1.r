
# Simulazione Monte Carlo: Media vs Mediana Campionaria

# --- SETTING DELLA SIMULAZIONE ---
n <- 100        # Dimensione campionaria
nsim <- 10000   # Numero di replicazioni Monte Carlo (B)
set.seed(111)   # Seed per la riproducibilita

# 1. SCENARIO GAUSSIANO PURO: X ~ N(0, 1)
media_gauss   <- replicate(nsim, mean(rnorm(n)))
mediana_gauss <- replicate(nsim, median(rnorm(n)))

# 2. SCENARIO CODA PESANTE: X ~ t di Student (df = 3)
media_t3   <- replicate(nsim, mean(rt(n, df = 3)))
mediana_t3 <- replicate(nsim, median(rt(n, df = 3)))

# 3. SCENARIO CONTAMINATO: 90% N(0,1) e 10% Outlier N(0,25)
rcontam <- function(n) {
  contaminato <- rbinom(n, size = 1, prob = 0.10)
  ifelse(contaminato == 0, rnorm(n, mean = 0, sd = 1), rnorm(n, mean = 0, sd = 5))
}
media_contam   <- replicate(nsim, mean(rcontam(n)))
mediana_contam <- replicate(nsim, median(rcontam(n)))

# CALCOLO E CONFRONTO DELLE METRICHE (MSE Empirico)
#theta=0

mse_m_gauss   <- mean(media_gauss^2)
mse_med_gauss <- mean(mediana_gauss^2)

mse_m_t3   <- mean(media_t3^2)
mse_med_t3 <- mean(mediana_t3^2)

mse_m_contam   <- mean(media_contam^2)
mse_med_contam <- mean(mediana_contam^2)

# Tabella riassuntiva dei risultati
risultati <- data.frame(
  Scenario = c("Gaussiano N(0,1)", "Student t (df=3)", "Contaminato (10% Outlier)"),
  MSE_Media = round(c(mse_m_gauss, mse_m_t3, mse_m_contam), 5),
  MSE_Mediana = round(c(mse_med_gauss, mse_med_t3, mse_med_contam), 5),
  Eff_Relativa = round(c(mse_m_gauss / mse_med_gauss, 
                         mse_m_t3 / mse_med_t3, 
                         mse_m_contam / mse_med_contam), 3)
)

print(risultati)

# CONFRONTO GRAFICO DELLE DISTRIBUZIONI MONTE CARLO
# (Istogrammi e stima della densita kernel)
par(mfrow = c(3, 2), mar = c(4, 4, 3, 1))

# Scenario 1: Gaussiana
hist(media_gauss, probability = TRUE, col = "#D3EDEC", 
     main = "Gaussiana: Media Campionaria", xlab = "Media", xlim = c(-0.5, 0.5))
lines(density(media_gauss), col = "#990F3D", lwd = 2)

hist(mediana_gauss, probability = TRUE, col = "#D3EDEC", 
     main = "Gaussiana: Mediana Campionaria", xlab = "Mediana", xlim = c(-0.5, 0.5))
lines(density(mediana_gauss), col = "#990F3D", lwd = 2)

# Scenario 2: t di Student
hist(media_t3, probability = TRUE, col = "#7788F3", 
     main = "t Student (df=3): Media Campionaria", xlab = "Media", xlim = c(-0.8, 0.8))
lines(density(media_t3), col = "#990F3D", lwd = 2)

hist(mediana_t3, probability = TRUE, col = "#7788F3", 
     main = "t Student (df=3): Mediana Campionaria", xlab = "Mediana", xlim = c(-0.8, 0.8))
lines(density(mediana_t3), col = "#990F3D", lwd = 2)

# Scenario 3: Contaminata
hist(media_contam, probability = TRUE, col = "#4A7C9C", 
     main = "Contaminata: Media Campionaria", xlab = "Media", xlim = c(-0.8, 0.8))
lines(density(media_contam), col = "#990F3D", lwd = 2)

hist(mediana_contam, probability = TRUE, col = "#4A7C9C", 
     main = "Contaminata: Mediana Campionaria", xlab = "Mediana", xlim = c(-0.8, 0.8))
lines(density(mediana_contam), col = "#990F3D", lwd = 2)

par(mfrow = c(1, 1))

#barplot
b <- barplot(risultati$Eff_Relativa, names.arg = risultati$scenario, col = c("yellow", "brown", "blue"),
             ylab = "ER = MSE(media) / MSE(mediana)", ylim = c(0, max(risultati$Eff_Relativa) * 1.15),
             main = paste("Efficienza relativa (n =", n, ")"), cex.names = 0.85)
abline(h = 1, lty = 2)
text(b, risultati$Eff_Relativa, labels = round(risultati$Eff_Relativa, 2), pos = 3, cex = 0.9)
