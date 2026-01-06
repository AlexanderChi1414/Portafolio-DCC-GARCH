# --- 1. Importación de librerías --- ####

library(tidyquant)
library(tidyverse)
library(rmgarch)
library(PortfolioAnalytics)
library(PerformanceAnalytics)
library(ROI)
library(ROI.plugin.quadprog)
library(ROI.plugin.glpk)
library(DEoptim)
library(urca)
library(tseries)

# --- 2. Carga de insumos --- ####

# Definir tickers
tickers = c('WMT', 'JNJ', 'NKE', 'CROX')

# Descargar datos
getSymbols(tickers, from = '2023-01-01', to = '2025-11-01')

# Combinar las variables
df <- cbind(WMT$WMT.Close, JNJ$JNJ.Close, NKE$NKE.Close, CROX$CROX.Close)

# Cambiar nombres de las variables
colnames(df) <- c("WMT", "JNJ", "NKE", "CROX")

# Calcular rendimientos logaritmicos
dfr <- na.omit(diff(log(df)))

# Calcular los rendimientos cuadraticos
dfr2 <- dfr**2


# --- 4. Revision de la series de tiempo --- ####
# Series en niveles
par(mfrow = c(2, 2))
plot(df$WMT, type = "l", main = "WMT")
plot(df$JNJ, type = "l", main = "JNJ")
plot(df$NKE,type = "l", main = "NKE")
plot(df$CROX, type = "l", main = "CROX")

# Estacionariedad
summary(ur.df(df$WMT, type = 'trend'))
summary(ur.df(df$JNJ, type = 'trend'))
summary(ur.df(df$NKE, type = 'trend'))
summary(ur.df(df$CROX, type = 'trend'))

summary(ur.df(dfr$WMT, type = 'none'))
summary(ur.df(dfr$JNJ, type = 'none'))
summary(ur.df(dfr$NKE, type = 'none'))
summary(ur.df(dfr$CROX, type = 'none'))

# Series en retornos
par(mfrow = c(2, 2))
plot(dfr$WMT, type = "l", main = "WMT")
plot(dfr$JNJ, type = "l", main = "JNJ")
plot(dfr$NKE,type = "l", main = "NKE")
plot(dfr$CROX, type = "l", main = "CROX")
# nota: Se observa la heterocedasticidad, por eso se usa GARCH

# ACF de los retornos
par(mfrow = c(2, 2))
acf(dfr$WMT, main = "ACF - WMT")
acf(dfr$JNJ, main = "ACF - JNJ")
acf(dfr$NKE, main = "ACF - NKE")
acf(dfr$CROX, main = "ACF - CROX")
# nota: Los retornos son ruido blanco, no es aplicable ARMA

# Retornos cuadraticos
par(mfrow = c(2, 2))
plot(dfr2$WMT, type = "l", main = "WMT")
plot(dfr2$JNJ, type = "l", main = "JNJ")
plot(dfr2$NKE,type = "l", main = "NKE")
plot(dfr2$CROX, type = "l", main = "CROX")

# PACF  de los retornos cuadraticos
par(mfrow = c(2, 2)
acf(dfr2$WMT, main = "ACF - WMT")
acf(dfr2$JNJ, main = "ACF - JNJ")
acf(dfr2$NKE, main = "ACF - NKE")
acf(dfr2$CROX, main = "ACF - CROX")

# PACF  de los retornos cuadraticos
par(mfrow = c(2, 2))
pacf(dfr2$WMT, main = "PACF - WMT")
pacf(dfr2$JNJ, main = "PACF - JNJ")
pacf(dfr2$NKE, main = "PACF - NKE")
pacf(dfr2$CROX, main = "PACF - CROX")
# Parece ser que los GARCH (1,1), no van a funciona bien pero le calamos.

# Histograma
par(mfrow = c(2, 2))
# --- WMT ---
hist(dfr$WMT,
     breaks = 100,
     probability = TRUE,
     main = "WMT",
     xlab = "", col = "lightgray", border = "white")

curve(dnorm(x, mean(dfr$WMT, na.rm=TRUE), sd(dfr$WMT, na.rm=TRUE)),
      add = TRUE, lwd = 1.5, col = "royalblue")

# --- JNJ ---
hist(dfr$JNJ,
     breaks = 100,
     probability = TRUE,
     main = "JNJ",
     xlab = "", col = "lightgray", border = "white")

curve(dnorm(x, mean(dfr$JNJ, na.rm=TRUE), sd(dfr$JNJ, na.rm=TRUE)),
      add = TRUE, lwd = 1.5, col = "royalblue")

# --- NKE ---
hist(dfr$NKE,
     breaks = 100,
     probability = TRUE,
     main = "NKE",
     xlab = "", col = "lightgray", border = "white")

curve(dnorm(x, mean(dfr$NKE, na.rm=TRUE), sd(dfr$NKE, na.rm=TRUE)),
      add = TRUE, lwd = 1.5, col = "royalblue")

# --- CROX ---
hist(dfr$CROX,
     breaks = 100,
     probability = TRUE,
     main = "CROX",
     xlab = "", col = "lightgray", border = "white")

curve(dnorm(x, mean(dfr$CROX, na.rm=TRUE), sd(dfr$CROX, na.rm=TRUE)),
      add = TRUE, lwd = 1.5, col = "royalblue")

# Prueba de normalidad
jarque.bera.test(dfr$WMT)
jarque.bera.test(dfr$JNJ)
jarque.bera.test(dfr$NKE)
jarque.bera.test(dfr$CROX)


# --- 3. DCC GARCH --- ####

# GARCH
uspec <- ugarchspec(
  mean.model = list(armaOrder = c(0, 0)),
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  distribution.model = "std"
)

# DCC
spec_dcc <- dccspec(
  uspec = multispec(replicate(ncol(dfr), uspec)),  
  dccOrder = c(1, 1),
  distribution = "mvt"
)

# DCC GARCH para la dataset
fit_dcc <- dccfit(spec_dcc, data = dfr)

# Ver resultado
fit_dcc

# Obtener las matrices
cor_dcc <- rcor(fit_dcc)
cov_dcc <- rcov(fit_dcc)

# Forecast
fcast <- dccforecast(fit_dcc, n.ahead = 20)
cor_forecast <- rcor(fcast)
cov_forecast <- rcov(fcast)

# Extraer las 20 matrices de forecast
mats_cor <- cor_forecast[[1]]
mats_cov <- cov_forecast[[1]]

# Promedio elemento por elemento
prom_cor <- Reduce("+", lapply(1:20, function(i) mats_cor[,,i])) / 20
prom_cov <- Reduce("+", lapply(1:20, function(i) mats_cov[,,i])) / 20

# Exportar
saveRDS(cor_dcc, "C:/Users/Alexander/OneDrive/桌面/Proyecto final mercado de capitales/cor_dcc.rds")
saveRDS(cov_dcc, "C:/Users/Alexander/OneDrive/桌面/Proyecto final mercado de capitales/cov_dcc.rds")
saveRDS(prom_cor, "C:/Users/Alexander/OneDrive/桌面/Proyecto final mercado de capitales/prom_cor.rds")
saveRDS(prom_cov, "C:/Users/Alexander/OneDrive/桌面/Proyecto final mercado de capitales/prom_cov.rds")
