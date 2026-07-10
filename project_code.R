# ============================================================
# Projekt: Cross-Spectral Analysis of Stock Prices and Search Volume
# Plain R Script Version
# ============================================================
library(quantmod)
library(tidyverse)
library(lubridate)
library(zoo)
library(xts)
library(gtrendsR)
library(tseries)
library(urca)
library(forecast)
library(vars)
library(lmtest)
library(TSA)
library(astsa)
library(freqdom)
library(ggplot2)


# ============================================================
# DATEN VORBEREITEN
# ============================================================

## ---- Kursdaten holen ----

getSymbols("AAPL", src = "yahoo", from = "2020-01-01", to = "2025-12-31")
getSymbols("TSLA", src = "yahoo", from = "2020-01-01", to = "2025-12-31")
getSymbols("AMZN", src = "yahoo", from = "2020-01-01", to = "2025-12-31")
getSymbols("MSFT", src = "yahoo", from = "2020-01-01", to = "2025-12-31")
getSymbols("NVDA", src = "yahoo", from = "2020-01-01", to = "2025-12-31")

## ---- Google Trends: Apple (Basis-Referenz) ----

files <- c(
  "apple_2020.csv",
  "apple_2021.csv",
  "apple_2022.csv",
  "apple_2023.csv",
  "apple_2024.csv",
  "apple_2025.csv"
)

trend_list <- lapply(files, function(file){
  temp <- read.csv(file, skip = 2, header = FALSE)
  colnames(temp) <- c("date", "trends")
  temp
})

trends <- dplyr::bind_rows(trend_list)

trends$date <- as.Date(trends$date)
trends$trends[trends$trends == "<1"] <- 0
trends$trends <- as.numeric(trends$trends)

cat("\n##### APPLE TRENDS: head/tail/nrow #####\n")
print(head(trends))
print(tail(trends))
print(nrow(trends))

## ---- Google Trends: Tesla, Amazon, Microsoft, Nvidia (rescaled auf Apple-Skala) ----

rescale_stock_trends <- function(stock, years, apple_standalone) {
  
  files <- paste0(tolower(stock), "_", years, ".csv")
  
  result_list <- lapply(files, function(file) {
    
    df <- read.csv(file, skip = 2, header = TRUE, check.names = FALSE)
    colnames(df) <- c("date", "stock_trend", "apple_in_batch")
    
    df$date <- as.Date(df$date)
    
    df$stock_trend[df$stock_trend == "<1"] <- 0
    df$apple_in_batch[df$apple_in_batch == "<1"] <- 0
    df$stock_trend <- as.numeric(df$stock_trend)
    df$apple_in_batch <- as.numeric(df$apple_in_batch)
    
    apple_match <- apple_standalone[apple_standalone$date %in% df$date, ]
    merged <- merge(df, apple_match, by = "date")
    
    faktor <- mean(merged$trends / merged$apple_in_batch, na.rm = TRUE)
    
    df$rescaled <- df$stock_trend * faktor
    df[, c("date", "rescaled")]
  })
  
  out <- dplyr::bind_rows(result_list)
  colnames(out)[2] <- stock
  out
}

tesla_trends     <- rescale_stock_trends("tesla", 2020:2025, trends)
amazon_trends    <- rescale_stock_trends("amazon", 2020:2025, trends)
microsoft_trends <- rescale_stock_trends("microsoft", 2020:2025, trends)
nvidia_trends    <- rescale_stock_trends("nvidia", 2020:2025, trends)

colnames(microsoft_trends)[2] <- "microsoft"

## ---- S&P 500 holen (gemeinsame Kontrollvariable) ----

getSymbols("^GSPC", src = "yahoo", from = "2020-01-01", to = "2025-12-31")

sp500 <- Ad(GSPC)
weekly_sp500 <- period.apply(sp500, endpoints(sp500, on = "weeks"), last)
weekly_sp500 <- na.omit(weekly_sp500)
sp500_ret <- diff(log(weekly_sp500))
sp500_ret <- na.omit(sp500_ret)

cat("\n##### SP500: head/nrow #####\n")
print(head(sp500_ret))
print(nrow(sp500_ret))

## ---- VIX holen (gemeinsame Kontrollvariable) ----

getSymbols("^VIX", src = "yahoo", from = "2020-01-01", to = "2025-12-31")

vix <- Ad(VIX)
weekly_vix <- period.apply(vix, endpoints(vix, on = "weeks"), last)
weekly_vix <- na.omit(weekly_vix)

cat("\n##### VIX: head/nrow #####\n")
print(head(weekly_vix))
print(nrow(weekly_vix))

cat("\n##### VIX STATIONARITY: ADF #####\n")
print(adf.test(weekly_vix))

cat("\n##### VIX STATIONARITY: KPSS #####\n")
print(kpss.test(weekly_vix))

dlog_vix <- na.omit(diff(log(weekly_vix)))

cat("\n##### DLOG VIX STATIONARITY: ADF #####\n")
print(adf.test(dlog_vix))

cat("\n##### DLOG VIX STATIONARITY: KPSS #####\n")
print(kpss.test(dlog_vix))


# ============================================================
# APPLE
# ============================================================

## ---- Daten vorbereiten ----

price_apple <- Ad(AAPL)
volume_apple <- Vo(AAPL)

weekly_price_apple <- period.apply(price_apple, endpoints(price_apple, on = "weeks"), last)
weekly_returns_apple <- na.omit(diff(log(weekly_price_apple)))
weekly_volume_apple <- apply.weekly(volume_apple, FUN = function(x) mean(x))

## ---- Trends vorbereiten (Freitag-Shift) ----

trends_xts_apple <- xts(trends$trends, order.by = trends$date)
index(trends_xts_apple) <- index(trends_xts_apple) + 5

## ---- Daten mergen ----

data_all_apple <- na.omit(merge(
  weekly_returns_apple, trends_xts_apple, weekly_volume_apple, sp500_ret, weekly_vix
))
colnames(data_all_apple) <- c("return", "trends", "volume", "sp500", "vix")

cat("\n##### APPLE: dim/head/summary/anyNA #####\n")
print(dim(data_all_apple))
print(head(data_all_apple))
print(summary(data_all_apple))
print(anyNA(data_all_apple))

## ---- Stationarity Tests ----

cat("\n##### APPLE STATIONARITY: ADF #####\n")
print(adf.test(data_all_apple$return))
print(adf.test(data_all_apple$trends))
print(adf.test(log(data_all_apple$volume)))
print(adf.test(data_all_apple$sp500))
print(adf.test(data_all_apple$vix))

cat("\n##### APPLE STATIONARITY: KPSS #####\n")
print(kpss.test(data_all_apple$return))
print(kpss.test(data_all_apple$trends))
print(kpss.test(log(data_all_apple$volume)))
print(kpss.test(data_all_apple$sp500))
print(kpss.test(data_all_apple$vix))

dlog_volume_apple <- na.omit(diff(log(data_all_apple$volume)))

cat("\n##### APPLE DLOG VOLUME STATIONARITY #####\n")
print(adf.test(dlog_volume_apple))
print(kpss.test(dlog_volume_apple))

## ---- stationaere Daten fuer Analyse ----

analysis_data_apple <- na.omit(merge(
  data_all_apple$return, data_all_apple$trends,
  diff(log(data_all_apple$volume)), data_all_apple$sp500, data_all_apple$vix
))
colnames(analysis_data_apple) <- c("return", "trends", "dlog_volume", "sp500", "vix")

cat("\n##### APPLE: Korrelationsmatrix #####\n")
print(cor(analysis_data_apple))

## ---- Explorative Analyse ----

plot(data_all_apple$return)              # PLOT [APPLE-1]: Return Zeitreihe
plot(data_all_apple$trends)              # PLOT [APPLE-2]: Trends Zeitreihe
acf(data_all_apple$return)               # PLOT [APPLE-3]: ACF Return
acf(data_all_apple$trends)               # PLOT [APPLE-4]: ACF Trends
hist(data_all_apple$return)              # PLOT [APPLE-5]: Histogramm Return

## ---- Cross Correlation Function ----

x_apple <- as.numeric(analysis_data_apple$trends)
y_apple <- as.numeric(analysis_data_apple$return)
ccf(x_apple, y_apple, lag.max = 12, main = "CCF: Google Trends vs Returns - Apple")
# PLOT [APPLE-6]: CCF Trends vs Returns

## ---- Granger Causality ----

cat("\n##### APPLE: VARselect #####\n")
print(VARselect(analysis_data_apple, lag.max = 10, type = "const"))

var_apple <- VAR(analysis_data_apple, p = 1, type = "const")

cat("\n##### APPLE: VAR Summary #####\n")
print(summary(var_apple))

cat("\n##### APPLE: VAR Roots (Stabilitaet) #####\n")
print(roots(var_apple))

cat("\n##### APPLE: Granger Test trends -> return #####\n")
print(causality(var_apple, cause = "trends"))

cat("\n##### APPLE: Granger Test return -> trends #####\n")
print(causality(var_apple, cause = "return"))

## ---- Cross Spectral Analysis ----

spec.pgram(cbind(analysis_data_apple$return, analysis_data_apple$trends),
           spans = c(5,5), plot = TRUE)
# PLOT [APPLE-7]: Spectrum (spec.pgram)

spec_result_apple <- mvspec(cbind(analysis_data_apple$return, analysis_data_apple$trends),
                            spans = c(5,5), plot = TRUE)
# PLOT [APPLE-8]: Kohaerenz + Phase (mvspec)

## ---- Diagnostics ----

cat("\n##### APPLE: Serial Correlation Test #####\n")
print(serial.test(var_apple))

cat("\n##### APPLE: Stability Test #####\n")
print(stability(var_apple))

cat("\n##### APPLE: Normality Test #####\n")
print(normality.test(var_apple))

## ---- Impulse Response Functions ----

irf_result_apple <- irf(var_apple, impulse = "trends", response = "return",
                        n.ahead = 12, boot = TRUE)
plot(irf_result_apple)
# PLOT [APPLE-9]: IRF (Trends-Schock auf Return)


# ============================================================
# TESLA
# ============================================================

price_tesla <- Ad(TSLA)
volume_tesla <- Vo(TSLA)

weekly_price_tesla <- period.apply(price_tesla, endpoints(price_tesla, on = "weeks"), last)
weekly_returns_tesla <- na.omit(diff(log(weekly_price_tesla)))
weekly_volume_tesla <- apply.weekly(volume_tesla, FUN = function(x) mean(x))

trends_xts_tesla <- xts(tesla_trends$tesla, order.by = tesla_trends$date)
index(trends_xts_tesla) <- index(trends_xts_tesla) + 5

data_all_tesla <- na.omit(merge(
  weekly_returns_tesla, trends_xts_tesla, weekly_volume_tesla, sp500_ret, weekly_vix
))
colnames(data_all_tesla) <- c("return", "trends", "volume", "sp500", "vix")

cat("\n##### TESLA: dim/head/anyNA #####\n")
print(dim(data_all_tesla))
print(head(data_all_tesla))
print(anyNA(data_all_tesla))

cat("\n##### TESLA STATIONARITY: ADF #####\n")
print(adf.test(data_all_tesla$return))
print(adf.test(data_all_tesla$trends))
print(adf.test(log(data_all_tesla$volume)))
print(adf.test(data_all_tesla$sp500))
print(adf.test(data_all_tesla$vix))

cat("\n##### TESLA STATIONARITY: KPSS #####\n")
print(kpss.test(data_all_tesla$return))
print(kpss.test(data_all_tesla$trends))
print(kpss.test(log(data_all_tesla$volume)))
print(kpss.test(data_all_tesla$sp500))
print(kpss.test(data_all_tesla$vix))

dlog_volume_tesla <- na.omit(diff(log(data_all_tesla$volume)))

cat("\n##### TESLA DLOG VOLUME STATIONARITY #####\n")
print(adf.test(dlog_volume_tesla))
print(kpss.test(dlog_volume_tesla))

analysis_data_tesla <- na.omit(merge(
  data_all_tesla$return, data_all_tesla$trends,
  diff(log(data_all_tesla$volume)), data_all_tesla$sp500, data_all_tesla$vix
))
colnames(analysis_data_tesla) <- c("return", "trends", "dlog_volume", "sp500", "vix")

cat("\n##### TESLA: Korrelationsmatrix #####\n")
print(cor(analysis_data_tesla))

plot(data_all_tesla$return)              # PLOT [TESLA-1]: Return Zeitreihe
plot(data_all_tesla$trends)              # PLOT [TESLA-2]: Trends Zeitreihe
acf(data_all_tesla$return)               # PLOT [TESLA-3]: ACF Return
acf(data_all_tesla$trends)               # PLOT [TESLA-4]: ACF Trends
hist(data_all_tesla$return)              # PLOT [TESLA-5]: Histogramm Return

x_tesla <- as.numeric(analysis_data_tesla$trends)
y_tesla <- as.numeric(analysis_data_tesla$return)
ccf(x_tesla, y_tesla, lag.max = 12, main = "CCF: Google Trends vs Returns - Tesla")
# PLOT [TESLA-6]: CCF Trends vs Returns

cat("\n##### TESLA: VARselect #####\n")
print(VARselect(analysis_data_tesla, lag.max = 10, type = "const"))

var_tesla <- VAR(analysis_data_tesla, p = 1, type = "const")

cat("\n##### TESLA: VAR Summary #####\n")
print(summary(var_tesla))

cat("\n##### TESLA: VAR Roots (Stabilitaet) #####\n")
print(roots(var_tesla))

cat("\n##### TESLA: Granger Test trends -> return #####\n")
print(causality(var_tesla, cause = "trends"))

cat("\n##### TESLA: Granger Test return -> trends #####\n")
print(causality(var_tesla, cause = "return"))

spec.pgram(cbind(analysis_data_tesla$return, analysis_data_tesla$trends),
           spans = c(5,5), plot = TRUE)
# PLOT [TESLA-7]: Spectrum (spec.pgram)

spec_result_tesla <- mvspec(cbind(analysis_data_tesla$return, analysis_data_tesla$trends),
                            spans = c(5,5), plot = TRUE)
# PLOT [TESLA-8]: Kohaerenz + Phase (mvspec)

cat("\n##### TESLA: Serial Correlation Test #####\n")
print(serial.test(var_tesla))

cat("\n##### TESLA: Stability Test #####\n")
print(stability(var_tesla))

cat("\n##### TESLA: Normality Test #####\n")
print(normality.test(var_tesla))

irf_result_tesla <- irf(var_tesla, impulse = "trends", response = "return",
                        n.ahead = 12, boot = TRUE)
plot(irf_result_tesla)
# PLOT [TESLA-9]: IRF (Trends-Schock auf Return)


# ============================================================
# AMAZON
# ============================================================

price_amazon <- Ad(AMZN)
volume_amazon <- Vo(AMZN)

weekly_price_amazon <- period.apply(price_amazon, endpoints(price_amazon, on = "weeks"), last)
weekly_returns_amazon <- na.omit(diff(log(weekly_price_amazon)))
weekly_volume_amazon <- apply.weekly(volume_amazon, FUN = function(x) mean(x))

trends_xts_amazon <- xts(amazon_trends$amazon, order.by = amazon_trends$date)
index(trends_xts_amazon) <- index(trends_xts_amazon) + 5

data_all_amazon <- na.omit(merge(
  weekly_returns_amazon, trends_xts_amazon, weekly_volume_amazon, sp500_ret, weekly_vix
))
colnames(data_all_amazon) <- c("return", "trends", "volume", "sp500", "vix")

cat("\n##### AMAZON: dim/head/anyNA #####\n")
print(dim(data_all_amazon))
print(head(data_all_amazon))
print(anyNA(data_all_amazon))

cat("\n##### AMAZON STATIONARITY: ADF #####\n")
print(adf.test(data_all_amazon$return))
print(adf.test(data_all_amazon$trends))
print(adf.test(log(data_all_amazon$volume)))
print(adf.test(data_all_amazon$sp500))
print(adf.test(data_all_amazon$vix))

cat("\n##### AMAZON STATIONARITY: KPSS #####\n")
print(kpss.test(data_all_amazon$return))
print(kpss.test(data_all_amazon$trends))
print(kpss.test(log(data_all_amazon$volume)))
print(kpss.test(data_all_amazon$sp500))
print(kpss.test(data_all_amazon$vix))

dlog_volume_amazon <- na.omit(diff(log(data_all_amazon$volume)))

cat("\n##### AMAZON DLOG VOLUME STATIONARITY #####\n")
print(adf.test(dlog_volume_amazon))
print(kpss.test(dlog_volume_amazon))

analysis_data_amazon <- na.omit(merge(
  data_all_amazon$return, data_all_amazon$trends,
  diff(log(data_all_amazon$volume)), data_all_amazon$sp500, data_all_amazon$vix
))
colnames(analysis_data_amazon) <- c("return", "trends", "dlog_volume", "sp500", "vix")

cat("\n##### AMAZON: Korrelationsmatrix #####\n")
print(cor(analysis_data_amazon))

plot(data_all_amazon$return)              # PLOT [AMAZON-1]: Return Zeitreihe
plot(data_all_amazon$trends)              # PLOT [AMAZON-2]: Trends Zeitreihe
acf(data_all_amazon$return)               # PLOT [AMAZON-3]: ACF Return
acf(data_all_amazon$trends)               # PLOT [AMAZON-4]: ACF Trends
hist(data_all_amazon$return)              # PLOT [AMAZON-5]: Histogramm Return

x_amazon <- as.numeric(analysis_data_amazon$trends)
y_amazon <- as.numeric(analysis_data_amazon$return)
ccf(x_amazon, y_amazon, lag.max = 12, main = "CCF: Google Trends vs Returns - Amazon")
# PLOT [AMAZON-6]: CCF Trends vs Returns

cat("\n##### AMAZON: VARselect #####\n")
print(VARselect(analysis_data_amazon, lag.max = 10, type = "const"))

var_amazon <- VAR(analysis_data_amazon, p = 1, type = "const")

cat("\n##### AMAZON: VAR Summary #####\n")
print(summary(var_amazon))

cat("\n##### AMAZON: VAR Roots (Stabilitaet) #####\n")
print(roots(var_amazon))

cat("\n##### AMAZON: Granger Test trends -> return #####\n")
print(causality(var_amazon, cause = "trends"))

cat("\n##### AMAZON: Granger Test return -> trends #####\n")
print(causality(var_amazon, cause = "return"))

spec.pgram(cbind(analysis_data_amazon$return, analysis_data_amazon$trends),
           spans = c(5,5), plot = TRUE)
# PLOT [AMAZON-7]: Spectrum (spec.pgram)

spec_result_amazon <- mvspec(cbind(analysis_data_amazon$return, analysis_data_amazon$trends),
                             spans = c(5,5), plot = TRUE)
# PLOT [AMAZON-8]: Kohaerenz + Phase (mvspec)

cat("\n##### AMAZON: Serial Correlation Test #####\n")
print(serial.test(var_amazon))

cat("\n##### AMAZON: Stability Test #####\n")
print(stability(var_amazon))

cat("\n##### AMAZON: Normality Test #####\n")
print(normality.test(var_amazon))

irf_result_amazon <- irf(var_amazon, impulse = "trends", response = "return",
                         n.ahead = 12, boot = TRUE)
plot(irf_result_amazon)
# PLOT [AMAZON-9]: IRF (Trends-Schock auf Return)


# ============================================================
# MICROSOFT
# ============================================================

price_microsoft <- Ad(MSFT)
volume_microsoft <- Vo(MSFT)

weekly_price_microsoft <- period.apply(price_microsoft, endpoints(price_microsoft, on = "weeks"), last)
weekly_returns_microsoft <- na.omit(diff(log(weekly_price_microsoft)))
weekly_volume_microsoft <- apply.weekly(volume_microsoft, FUN = function(x) mean(x))

trends_xts_microsoft <- xts(microsoft_trends$microsoft, order.by = microsoft_trends$date)
index(trends_xts_microsoft) <- index(trends_xts_microsoft) + 5

data_all_microsoft <- na.omit(merge(
  weekly_returns_microsoft, trends_xts_microsoft, weekly_volume_microsoft, sp500_ret, weekly_vix
))
colnames(data_all_microsoft) <- c("return", "trends", "volume", "sp500", "vix")

cat("\n##### MICROSOFT: dim/head/anyNA #####\n")
print(dim(data_all_microsoft))
print(head(data_all_microsoft))
print(anyNA(data_all_microsoft))

cat("\n##### MICROSOFT STATIONARITY: ADF #####\n")
print(adf.test(data_all_microsoft$return))
print(adf.test(data_all_microsoft$trends))
print(adf.test(log(data_all_microsoft$volume)))
print(adf.test(data_all_microsoft$sp500))
print(adf.test(data_all_microsoft$vix))

cat("\n##### MICROSOFT STATIONARITY: KPSS #####\n")
print(kpss.test(data_all_microsoft$return))
print(kpss.test(data_all_microsoft$trends))
print(kpss.test(log(data_all_microsoft$volume)))
print(kpss.test(data_all_microsoft$sp500))
print(kpss.test(data_all_microsoft$vix))

dlog_volume_microsoft <- na.omit(diff(log(data_all_microsoft$volume)))

cat("\n##### MICROSOFT DLOG VOLUME STATIONARITY #####\n")
print(adf.test(dlog_volume_microsoft))
print(kpss.test(dlog_volume_microsoft))

analysis_data_microsoft <- na.omit(merge(
  data_all_microsoft$return, data_all_microsoft$trends,
  diff(log(data_all_microsoft$volume)), data_all_microsoft$sp500, data_all_microsoft$vix
))
colnames(analysis_data_microsoft) <- c("return", "trends", "dlog_volume", "sp500", "vix")

cat("\n##### MICROSOFT: Korrelationsmatrix #####\n")
print(cor(analysis_data_microsoft))

plot(data_all_microsoft$return)              # PLOT [MICROSOFT-1]: Return Zeitreihe
plot(data_all_microsoft$trends)              # PLOT [MICROSOFT-2]: Trends Zeitreihe
acf(data_all_microsoft$return)               # PLOT [MICROSOFT-3]: ACF Return
acf(data_all_microsoft$trends)               # PLOT [MICROSOFT-4]: ACF Trends
hist(data_all_microsoft$return)              # PLOT [MICROSOFT-5]: Histogramm Return

x_microsoft <- as.numeric(analysis_data_microsoft$trends)
y_microsoft <- as.numeric(analysis_data_microsoft$return)
ccf(x_microsoft, y_microsoft, lag.max = 12, main = "CCF: Google Trends vs Returns - Microsoft")
# PLOT [MICROSOFT-6]: CCF Trends vs Returns

cat("\n##### MICROSOFT: VARselect #####\n")
print(VARselect(analysis_data_microsoft, lag.max = 10, type = "const"))

var_microsoft <- VAR(analysis_data_microsoft, p = 1, type = "const")

cat("\n##### MICROSOFT: VAR Summary #####\n")
print(summary(var_microsoft))

cat("\n##### MICROSOFT: VAR Roots (Stabilitaet) #####\n")
print(roots(var_microsoft))

cat("\n##### MICROSOFT: Granger Test trends -> return #####\n")
print(causality(var_microsoft, cause = "trends"))

cat("\n##### MICROSOFT: Granger Test return -> trends #####\n")
print(causality(var_microsoft, cause = "return"))

spec.pgram(cbind(analysis_data_microsoft$return, analysis_data_microsoft$trends),
           spans = c(5,5), plot = TRUE)
# PLOT [MICROSOFT-7]: Spectrum (spec.pgram)

spec_result_microsoft <- mvspec(cbind(analysis_data_microsoft$return, analysis_data_microsoft$trends),
                                spans = c(5,5), plot = TRUE)
# PLOT [MICROSOFT-8]: Kohaerenz + Phase (mvspec)

cat("\n##### MICROSOFT: Serial Correlation Test #####\n")
print(serial.test(var_microsoft))

cat("\n##### MICROSOFT: Stability Test #####\n")
print(stability(var_microsoft))

cat("\n##### MICROSOFT: Normality Test #####\n")
print(normality.test(var_microsoft))

irf_result_microsoft <- irf(var_microsoft, impulse = "trends", response = "return",
                            n.ahead = 12, boot = TRUE)
plot(irf_result_microsoft)
# PLOT [MICROSOFT-9]: IRF (Trends-Schock auf Return)


# ============================================================
# NVIDIA
# ============================================================

price_nvidia <- Ad(NVDA)
volume_nvidia <- Vo(NVDA)

weekly_price_nvidia <- period.apply(price_nvidia, endpoints(price_nvidia, on = "weeks"), last)
weekly_returns_nvidia <- na.omit(diff(log(weekly_price_nvidia)))
weekly_volume_nvidia <- apply.weekly(volume_nvidia, FUN = function(x) mean(x))

trends_xts_nvidia <- xts(nvidia_trends$nvidia, order.by = nvidia_trends$date)
index(trends_xts_nvidia) <- index(trends_xts_nvidia) + 5

data_all_nvidia <- na.omit(merge(
  weekly_returns_nvidia, trends_xts_nvidia, weekly_volume_nvidia, sp500_ret, weekly_vix
))
colnames(data_all_nvidia) <- c("return", "trends", "volume", "sp500", "vix")

cat("\n##### NVIDIA: dim/head/anyNA #####\n")
print(dim(data_all_nvidia))
print(head(data_all_nvidia))
print(anyNA(data_all_nvidia))

cat("\n##### NVIDIA STATIONARITY: ADF #####\n")
print(adf.test(data_all_nvidia$return))
print(adf.test(data_all_nvidia$trends))
print(adf.test(log(data_all_nvidia$volume)))
print(adf.test(data_all_nvidia$sp500))
print(adf.test(data_all_nvidia$vix))

cat("\n##### NVIDIA STATIONARITY: KPSS #####\n")
print(kpss.test(data_all_nvidia$return))
print(kpss.test(data_all_nvidia$trends))
print(kpss.test(log(data_all_nvidia$volume)))
print(kpss.test(data_all_nvidia$sp500))
print(kpss.test(data_all_nvidia$vix))

dlog_volume_nvidia <- na.omit(diff(log(data_all_nvidia$volume)))

cat("\n##### NVIDIA DLOG VOLUME STATIONARITY #####\n")
print(adf.test(dlog_volume_nvidia))
print(kpss.test(dlog_volume_nvidia))

analysis_data_nvidia <- na.omit(merge(
  data_all_nvidia$return, data_all_nvidia$trends,
  diff(log(data_all_nvidia$volume)), data_all_nvidia$sp500, data_all_nvidia$vix
))
colnames(analysis_data_nvidia) <- c("return", "trends", "dlog_volume", "sp500", "vix")

cat("\n##### NVIDIA: Korrelationsmatrix #####\n")
print(cor(analysis_data_nvidia))

plot(data_all_nvidia$return)              # PLOT [NVIDIA-1]: Return Zeitreihe
plot(data_all_nvidia$trends)              # PLOT [NVIDIA-2]: Trends Zeitreihe
acf(data_all_nvidia$return)               # PLOT [NVIDIA-3]: ACF Return
acf(data_all_nvidia$trends)               # PLOT [NVIDIA-4]: ACF Trends
hist(data_all_nvidia$return)              # PLOT [NVIDIA-5]: Histogramm Return

x_nvidia <- as.numeric(analysis_data_nvidia$trends)
y_nvidia <- as.numeric(analysis_data_nvidia$return)
ccf(x_nvidia, y_nvidia, lag.max = 12, main = "CCF: Google Trends vs Returns - Nvidia")
# PLOT [NVIDIA-6]: CCF Trends vs Returns

cat("\n##### NVIDIA: VARselect #####\n")
print(VARselect(analysis_data_nvidia, lag.max = 10, type = "const"))

var_nvidia <- VAR(analysis_data_nvidia, p = 1, type = "const")

cat("\n##### NVIDIA: VAR Summary #####\n")
print(summary(var_nvidia))

cat("\n##### NVIDIA: VAR Roots (Stabilitaet) #####\n")
print(roots(var_nvidia))

cat("\n##### NVIDIA: Granger Test trends -> return #####\n")
print(causality(var_nvidia, cause = "trends"))

cat("\n##### NVIDIA: Granger Test return -> trends #####\n")
print(causality(var_nvidia, cause = "return"))

spec.pgram(cbind(analysis_data_nvidia$return, analysis_data_nvidia$trends),
           spans = c(5,5), plot = TRUE)
# PLOT [NVIDIA-7]: Spectrum (spec.pgram)

spec_result_nvidia <- mvspec(cbind(analysis_data_nvidia$return, analysis_data_nvidia$trends),
                             spans = c(5,5), plot = TRUE)
# PLOT [NVIDIA-8]: Kohaerenz + Phase (mvspec)

cat("\n##### NVIDIA: Serial Correlation Test #####\n")
print(serial.test(var_nvidia))

cat("\n##### NVIDIA: Stability Test #####\n")
print(stability(var_nvidia))

cat("\n##### NVIDIA: Normality Test #####\n")
print(normality.test(var_nvidia))

irf_result_nvidia <- irf(var_nvidia, impulse = "trends", response = "return",
                         n.ahead = 12, boot = TRUE)
plot(irf_result_nvidia)
# PLOT [NVIDIA-9]: IRF (Trends-Schock auf Return)


