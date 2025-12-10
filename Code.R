# MATH 271.2 Advanced Time Series and Forecasting
# Group 5 (Cheng, De Leon, Montemayor)
# Project 2 (Volatility Models)

# A. Importing Libraries and Datasets

# Time Series Libraries
library(TSA)
library(tseries)
library(itsmr)
library(forecast)
library(astsa)
library(fGarch)

# Data Preprocessing Libraries
library(zoo)
library(ggplot2)

df <- read.csv(file.choose()) # find usd_php.csv
df
df$Date <- as.Date(df$Date, format = "%Y-%m-%d")
df$Value <- na.locf(df$Value)
ggplot(df, aes(x = Date, y = Value)) +
  geom_line() +
  scale_x_date(date_breaks = "1 month", date_labels = "%Y-%m") +
  labs(title = "USD/PHP Exchange Rate Plot",
       y = "USD/PHP Exchange Rate") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(hjust = 0.5, size = 16, face = "bold"))
ts <- ts(df[,2])

# B. Hypothesis Testing
# 1. No Transformations
adf.test(ts)                       # p = 0.578 (Not stationary)
Box.test(ts, type = "Ljung")       # p < 0.01

# 2. First Difference
ts.d1 <- diff(ts)
adf.test(ts.d1)                    # p < 0.01
Box.test(ts.d1, type = "Ljung")    # p = 0.4611 (Not autocorrelated)

# 3. Second Difference
ts.d1.d1 <- diff(ts.d1)
adf.test(ts.d1.d1)                 # p < 0.01
Box.test(ts.d1.d1, type = "Ljung") # p < 0.01

# C. Mean Model
# 1. Order Determination
pacf(ts.d1.d1, lag = 30, main = "PACF of Second-Differenced Time Series") # p = 1, 2, ..., 6
acf(ts.d1.d1, lag = 30, main = "ACF of Second-Differenced Time Series") # q = 1, 2, 3

# 2. Modeling
aic_list <- list()
for (p in 1:6) {
  for (q in 1:3) {
    model <- Arima(ts, order = c(p, 2, q))
    aic_list[[paste0("(", p, ",2,", q, ")")]] <- AIC(model)
  }
}
aic_df <- data.frame(Model = names(aic_list), AIC = unlist(aic_list), row.names = NULL)
aic_df                        # ordered by p and q
aic_df[order(aic_df$AIC),]    # ordered by ascending AIC

ts.model <- Arima(ts, order = c(1, 2, 2))
ts.res <- ts.model$residuals

# D. Volatility Modeling
# 1. Check for ARCH effect
# Residuals Yt
pacf(ts.res, main = "PACF of ARIMA(1,2,2) Residuals")  # Minimally exceeding
acf(ts.res, main = "ACF of ARIMA(1,2,2) Residuals")    # Minimally exceeding
Box.test(ts.res, type = "Ljung")   # p = 0.9211
# Squared Residuals Yt^2
pacf(ts.res^2, main = "PACF of ARIMA(1,2,2) Squared Residuals") # p = 1, 9
acf(ts.res^2, main = "ACF of ARIMA(1,2,2) Squared Residuals")   # q = 1, 9
Box.test(ts.res^2, type = "Ljung") # p < 0.01, ARCH effect

# 2. garchFit with GARCH only
summary(garchFit(~garch(1,1), data = ts.res, trace = F)) # AIC = -1.132388
summary(garchFit(~garch(1,9), data = ts.res, trace = F)) # AIC = -1.155406
summary(garchFit(~garch(9,1), data = ts.res, trace = F)) # AIC = -1.0977059
summary(garchFit(~garch(9,9), data = ts.res, trace = F)) # AIC = -1.382020

# 3. garchFit with ARMA and GARCH (Joint Estimation)
volmodel1 <- garchFit(~arma(1,2) + garch(9,9), data = ts.d1.d1, trace = F) # AIC = -1.919292
summary(volmodel1)
volmodel1.stdres <- residuals(volmodel1, standardize = TRUE)
pacf(volmodel1.stdres, main = "PACF of ARIMA(1,2,2)-GARCH(9,9) Standardized Residuals")
acf(volmodel1.stdres, main = "ACF of ARIMA(1,2,2)-GARCH(9,9) Standardized Residuals")
Box.test(volmodel1.stdres, type = "Ljung")   # p = 0.05447 < significance level
pacf(volmodel1.stdres^2, main = "PACF of ARIMA(1,2,2)-GARCH(9,9) Squared Standardized Residuals")
acf(volmodel1.stdres^2, main = "ACF of ARIMA(1,2,2)-GARCH(9,9) Squared Standardized Residuals")
Box.test(volmodel1.stdres^2, type = "Ljung") # p = 0.1759
# The null hypothesis (no autocorrelation) is rejected, so the standardized residuals have autocorrelation. 
# We cannot proceed with the garch(9,9) model.

volmodel2 <- garchFit(~arma(1,2) + garch(1,9), data = ts.d1.d1, trace = F) # AIC = -1.177402
summary(volmodel2)
volmodel2.stdres <- residuals(volmodel2, standardize = TRUE)
pacf(volmodel2.stdres, main = "PACF of ARIMA(1,2,2)-GARCH(1,9) Standardized Residuals")
acf(volmodel2.stdres, main = "ACF of ARIMA(1,2,2)-GARCH(1,9) Standardized Residuals")
Box.test(volmodel2.stdres, type = "Ljung")   # p = 0.1991
pacf(volmodel2.stdres^2, main = "PACF of ARIMA(1,2,2)-GARCH(1,9) Squared Standardized Residuals")
acf(volmodel2.stdres^2, main = "ACF of ARIMA(1,2,2)-GARCH(1,9) Squared Standardized Residuals")
Box.test(volmodel2.stdres^2, type = "Ljung") # p = 0.1257
# None of the alpha and beta coefficients are significant.
# We cannot proceed with the garch(1,9) model.

volmodel3 <- garchFit(~arma(1,2) + garch(1,1), data = ts.d1.d1, trace = F) # AIC = -1.100172
summary(volmodel3)
volmodel3.stdres <- residuals(volmodel3, standardize = TRUE)
pacf(volmodel3.stdres, main = "PACF of ARIMA(1,2,2)-GARCH(1,1) Standardized Residuals")
acf(volmodel3.stdres, main = "ACF of ARIMA(1,2,2)-GARCH(1,1) Standardized Residuals")
Box.test(volmodel3.stdres, type = "Ljung")   # p = 0.6038
pacf(volmodel3.stdres^2, main = "PACF of ARIMA(1,2,2)-GARCH(1,1) Squared Standardized Residuals")
acf(volmodel3.stdres^2, main = "ACF of ARIMA(1,2,2)-GARCH(1,1) Squared Standardized Residuals")
Box.test(volmodel3.stdres^2, type = "Ljung") # p = 0.1257
# ma1, omega = alpha0, alpha1 are significant
# ar1, ma2, and beta1 are not significant
# We attempt a refinement of the model from (p,q,m,s) = (1,2,1,1) to (p,q,m,s) = (0,1,1,0).

volmodel4 <- garchFit(~arma(0,1) + garch(1,0), data = ts.d1.d1, trace = F) # AIC = -1.0245524
summary(volmodel4)
volmodel4.stdres <- residuals(volmodel4, standardize = TRUE)
pacf(volmodel4.stdres, main = "PACF of ARIMA(0,2,1)-GARCH(1,0) Standardized Residuals")
acf(volmodel4.stdres, main = "ACF of ARIMA(0,2,1)-GARCH(1,0) Standardized Residuals")
Box.test(volmodel4.stdres, type = "Ljung")   # p = 0.4889
pacf(volmodel4.stdres^2, main = "PACF of ARIMA(0,2,1)-GARCH(1,0) Squared Standardized Residuals")
acf(volmodel4.stdres^2, main = "ACF of ARIMA(0,2,1)-GARCH(1,0) Squared Standardized Residuals")
Box.test(volmodel4.stdres^2, type = "Ljung") # p = 0.898
# We return to volmodel3 (p,q,m,s) = (1,2,1,1)

# Tested only to check LB and coefficient significance
volmodel5 <- garchFit(~arma(1,2) + garch(9,1), data = ts.d1.d1, trace = F) # AIC = -1.0601468
summary(volmodel5)
volmodel5.stdres <- residuals(volmodel5, standardize = TRUE)
pacf(volmodel5.stdres, main = "PACF of ARIMA(1,2,2)-GARCH(9,1) Standardized Residuals")
acf(volmodel5.stdres, main = "ACF of ARIMA(1,2,2)-GARCH(9,1) Standardized Residuals")
Box.test(volmodel5.stdres, type = "Ljung")   # p = 0.6233
pacf(volmodel5.stdres^2, main = "PACF of ARIMA(1,2,2)-GARCH(9,1) Squared Standardized Residuals")
acf(volmodel5.stdres^2, main = "ACF of ARIMA(1,2,2)-GARCH(9,1) Squared Standardized Residuals")
Box.test(volmodel5.stdres^2, type = "Ljung") # p = 0.7954
# Majority of the alpha and beta coefficients are zero, and the standard errors are NaN.
# We cannot proceed with the garch(9,1) model.

# E. Forecasting
num_days <- 7 # up to 2025-07-23
pred <- predict(volmodel3, n.ahead = num_days, plot = T)
ts.d1.d1_forecast <- as.numeric(pred$meanForecast)
ts.d1_forecast <- numeric(num_days)
for (i in 1:num_days) {
  if (i == 1) {
    ts.d1_forecast[1] <- ts.d1[length(ts.d1)] + ts.d1.d1_forecast[1]
  }
  else {
    ts.d1_forecast[i] <- ts.d1_forecast[i-1] + ts.d1.d1_forecast[i] 
  }
}
ts_forecast <- numeric(num_days)
for (i in 1:num_days) {
  if (i == 1) {
    ts_forecast[1] <- ts[length(ts)] + ts.d1_forecast[1]
  }
  else {
    ts_forecast[i] <- ts_forecast[i-1] + ts.d1_forecast[i]
  }
}

dates <- seq(from = as.Date("2024-07-01"), by = "day", length.out = 381 + num_days)
df_ts_all <- data.frame(
  Date = dates,
  Value = c(ts, ts_forecast), 
  Color = ifelse(dates >= as.Date("2025-07-17"), "Forecast", "Historical")
)

ggplot(df_ts_all, aes(x = Date, y = Value, color = Color)) +
  geom_line() +
  scale_x_date(date_breaks = "1 month", date_labels = "%Y-%m") +
  labs(title = "USD/PHP Exchange Rate Forecast",
       y = "USD/PHP Exchange Rate") +
  scale_color_manual(
    values = c("Forecast" = "red", "Historical" = "black"),
    name = "Type"
  ) +
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.title = element_text(hjust = 0.5, size = 16, face = "bold"))