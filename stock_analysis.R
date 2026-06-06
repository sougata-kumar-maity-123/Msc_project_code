#install.packages("zoo")
#install.packages("dplyr")
#install.packages("vars")

library(zoo)
library(dplyr)
library(vars)
# Load dataset_SBI
data_sbi<- read.csv("C:\\Users\\Sougata\\Desktop\\SBI_HDFC\\sbi_2001_2026)c.csv")
sum(is.na(data_sbi))
sum(duplicated(data_sbi))
########################
# Convert Date column
data_sbi$Date <- as.Date(data_sbi$Date, format = "%d-%b-%y")

# Remove old WAP column
data_sbi$WAP <- NULL

# Create week groups (5 rows = 1 week)
data_sbi$Week <- ceiling(seq_len(nrow(data_sbi))/5)

# Convert to weekly data using average (last 2 rows will also be averaged)
weekly_data_sbi <- aggregate(. ~ Week, data = data_sbi[ , -1], FUN = mean)

# Convert shares to integer using rounding (box value)
weekly_data_sbi$Average.No.of.Shares <- round(weekly_data_sbi$Average.No.of.Shares)

# Recalculate WAP and keep only 2 decimal places
weekly_data_sbi$WAP <- round(weekly_data_sbi$Total.Turnover..Rs.. / weekly_data_sbi$Average.No.of.Shares, 2)
# Save cleaned dataset
#write.csv(weekly_data_sbi, "SBI_weekly_clean_data_1.csv", row.names = FALSE)
write.csv(weekly_data_sbi,
          "C:\\Users\\Sougata\\Desktop\\MSC_Project\\SBI_weekly_clean_data.csv",
          row.names = FALSE)
# Check first rows
head(weekly_data_sbi)
##########################

open_sbi_ts  <- ts(weekly_data_sbi$Open.Price,  start=c(2001,1), frequency=52)
close_sbi_ts <- ts(weekly_data_sbi$Close.Price, start=c(2001,1), frequency=52)
high_sbi_ts  <- ts(weekly_data_sbi$High.Price,  start=c(2001,1), frequency=52)
low_sbi_ts   <- ts(weekly_data_sbi$Low.Price,   start=c(2001,1), frequency=52)

# -----------------------------
# Plot all 4 variables together
# -----------------------------

plot(open_sbi_ts, type="l", col="blue", lwd=2,
     xlab="Time (Weeks)", ylab="Price",
     main="Weekly Stock Prices for SBI")

lines(close_sbi_ts, col="red", lwd=2)
lines(high_sbi_ts, col="green", lwd=2)
lines(low_sbi_ts, col="purple", lwd=2)

legend("topright",
       legend=c("Open Price","Close Price","High Price","Low Price"),
       col=c("blue","red","green","purple"),
       lwd=2)
#########################################
# data for hdfc
data_hdfc <- read.csv("C:\\Users\\Sougata\\Desktop\\SBI_HDFC\\hdfc_bank_final.csv")
sum(is.na(data_hdfc))
sum(duplicated(data_hdfc$Date))
# Remove duplicate rows based on Date
data_hdfc<- data_hdfc[!duplicated(data_hdfc$Date), ]
sum(duplicated(data_hdfc$Date))
# Convert Date column
data_hdfc$Date <- as.Date(data_hdfc$Date, format = "%d-%b-%y")

# Remove old WAP column
data_hdfc$WAP <- NULL

# Create week groups (5 rows = 1 week)
data_hdfc$Week <- ceiling(seq_len(nrow(data_hdfc))/5)

# Convert to weekly data using average (last 2 rows will also be averaged)
weekly_data_hdfc <- aggregate(. ~ Week, data= data_hdfc[ , -1], FUN = mean)

# Convert shares to integer using rounding (box value)
weekly_data_hdfc$Average.No.of.Shares <- round(weekly_data_hdfc$Average.No.of.Shares)

# Recalculate WAP and keep only 2 decimal places
weekly_data_hdfc$WAP <- round(weekly_data_hdfc$Total.Turnover..Rs.. / weekly_data_hdfc$Average.No.of.Shares, 2)
# Save cleaned dataset
#write.csv(weekly_data_hdfc, "HDFC_weekly_clean_data_2.csv", row.names = FALSE)
write.csv(weekly_data_hdfc,
          "C:\\Users\\Sougata\\Desktop\\MSC_Project\\HDFC_weekly_clean_data.csv",
          row.names = FALSE)
# Check first rows
head(weekly_data_hdfc)
open_hdfc_ts  <- ts(weekly_data_hdfc$Open.Price,  start=c(2001,1), frequency=52)
close_hdfc_ts <- ts(weekly_data_hdfc$Close.Price, start=c(2001,1), frequency=52)
high_hdfc_ts  <- ts(weekly_data_hdfc$High.Price,  start=c(2001,1), frequency=52)
low_hdfc_ts   <- ts(weekly_data_hdfc$Low.Price,   start=c(2001,1), frequency=52)

# -----------------------------
# Plot all 4 variables together
# -----------------------------

plot(open_hdfc_ts, type="l", col="blue", lwd=2,
     xlab="Time (Weeks)", ylab="Price",
     main="Weekly Stock Prices for HDFC")

lines(close_hdfc_ts, col="red", lwd=2)
lines(high_hdfc_ts, col="green", lwd=2)
lines(low_hdfc_ts, col="purple", lwd=2)

legend("bottomright",
       legend=c("Open Price","Close Price","High Price","Low Price"),
       col=c("blue","red","green","purple"),
       lwd=2)
# Convert Total Turnover to time series
turnover_sbi_ts  <- ts(weekly_data_sbi$Total.Turnover..Rs..,  start=c(2001,1), frequency=52)
turnover_hdfc_ts <- ts(weekly_data_hdfc$Total.Turnover..Rs.., start=c(2001,1), frequency=52)

# Plot SBI turnover
plot(turnover_sbi_ts, type="l", col="blue", lwd=2,
     xlab="Time (Weeks)", ylab="Total Turnover (Rs.)",
     main="Weekly Total Turnover Comparison (SBI vs HDFC)")

# Add HDFC turnover
lines(turnover_hdfc_ts, col="red", lwd=2)

# Add legend
legend("topright",
       legend=c("SBI Turnover","HDFC Turnover"),
       col=c("blue","red"),
       lwd=2)
# Convert Average Number of Shares to time series
shares_sbi_ts  <- ts(weekly_data_sbi$Average.No.of.Shares,  start=c(2001,1), frequency=52)
shares_hdfc_ts <- ts(weekly_data_hdfc$Average.No.of.Shares, start=c(2001,1), frequency=52)

# Plot SBI shares
plot(shares_sbi_ts, type="l", col="blue", lwd=2,
     xlab="Time (Weeks)", ylab="Average Number of Shares",
     main="Weekly Average Shares Comparison (SBI vs HDFC)")

# Add HDFC shares
lines(shares_hdfc_ts, col="red", lwd=2)

# Add legend
legend("topleft",
       legend=c("SBI Avg Shares","HDFC Avg Shares"),
       col=c("blue","red"),
       lwd=2)
######################################### Share vs turnover#################################
#########################################
# Scatter Plot: Shares vs Turnover - SBI
#########################################

plot(weekly_data_sbi$Average.No.of.Shares,
     weekly_data_sbi$Total.Turnover..Rs..,
     col="blue",
     pch=16,
     xlab="Average Number of Shares",
     ylab="Total Turnover (Rs.)",
     main="SBI: Shares vs Turnover")

# Add regression line
abline(lm(Total.Turnover..Rs.. ~ Average.No.of.Shares,
          data = weekly_data_sbi),
       col="red", lwd=2)

#########################################
# Scatter Plot: Shares vs Turnover - HDFC
#########################################

plot(weekly_data_hdfc$Average.No.of.Shares,
     weekly_data_hdfc$Total.Turnover..Rs..,
     col="darkgreen",
     pch=16,
     xlab="Average Number of Shares",
     ylab="Total Turnover (Rs.)",
     main="HDFC: Shares vs Turnover")

# Add regression line
abline(lm(Total.Turnover..Rs.. ~ Average.No.of.Shares,
          data = weekly_data_hdfc),
       col="red", lwd=2)


######### Trend line of total Turnover
# Plot SBI turnover
plot(turnover_sbi_ts, type="l", col="blue", lwd=1,
     xlab="Time (Weeks)", ylab="Total Turnover (Rs.)",
     main="Trend of Weekly Total Turnover (SBI vs HDFC)")

# Add HDFC turnover
lines(turnover_hdfc_ts, col="red", lwd=1)

# Add trend lines using moving average smoothing
sbi_trend  <- stats::filter(turnover_sbi_ts, rep(1/10, 10), sides=2)
hdfc_trend <- stats::filter(turnover_hdfc_ts, rep(1/10, 10), sides=2)

lines(sbi_trend, col="green", lwd=3)
lines(hdfc_trend, col="black", lwd=3)

legend("topright",
       legend=c("SBI Weekly","HDFC Weekly","SBI Trend","HDFC Trend"),
       col=c("blue","red","green","black"),
       lwd=c(1,1,3,3))
##################Code to fit and plot linear trend lines for both banks#############################
# Create time index
time_sbi  <- 1:length(turnover_sbi_ts)
time_hdfc <- 1:length(turnover_hdfc_ts)

# Fit linear trend models
model_sbi  <- lm(turnover_sbi_ts ~ time_sbi)
model_hdfc <- lm(turnover_hdfc_ts ~ time_hdfc)

# Plot original series
plot(turnover_sbi_ts, type="l", col="blue", lwd=1,
     xlab="Time (Weeks)", ylab="Total Turnover (Rs.)",
     main="Linear Trend of Total Turnover (SBI vs HDFC)")

lines(turnover_hdfc_ts, col="red", lwd=1)

# Add fitted trend lines
lines(ts(fitted(model_sbi), start=c(2001,1), frequency=52),
      col="green", lwd=3)

lines(ts(fitted(model_hdfc), start=c(2001,1), frequency=52),
      col="black", lwd=3)

legend("topleft",
       legend=c("SBI Weekly","HDFC Weekly","SBI Trend","HDFC Trend"),
       col=c("blue","red","green","black"),
       lwd=c(1,1,3,3))
######################################
mean(weekly_data_sbi$Close.Price)
mean(weekly_data_hdfc$Close.Price)
sbi_price_ts  <- ts(weekly_data_sbi$Close.Price,  start=c(2001,1), frequency=52)
hdfc_price_ts <- ts(weekly_data_hdfc$Close.Price, start=c(2001,1), frequency=52)

plot(sbi_price_ts, type="l", col="blue", lwd=2,
     xlab="Time (Weeks)", ylab="Close Price",
     main="Stock Price Comparison (SBI vs HDFC)")

lines(hdfc_price_ts, col="red", lwd=2)

legend("topright",
       legend=c("SBI","HDFC"),
       col=c("blue","red"),
       lwd=2)
######################### ADF test#### Statonarity Check for SBI
#install.packages("tseries")  
library(tseries)
vars <- c("Open.Price","Close.Price","High.Price","Low.Price",
          "Average.No.of.Shares","Total.Turnover..Rs..")

for(v in vars){
  cat("\nADF Test for:", v, "\n")
  print(adf.test(weekly_data_sbi[[v]]))
}
########### take diff######################
diff_open_sbi  <- diff(weekly_data_sbi$Open.Price)
diff_close_sbi <- diff(weekly_data_sbi$Close.Price)
diff_high_sbi  <- diff(weekly_data_sbi$High.Price)
diff_low_sbi   <- diff(weekly_data_sbi$Low.Price)
adf.test(diff_open_sbi)
adf.test(diff_close_sbi)
adf.test(diff_high_sbi)
adf.test(diff_low_sbi)
######################### ADF test#### Statonarity Check for HDFC
vars <- c("Open.Price","Close.Price","High.Price","Low.Price",
          "Average.No.of.Shares","Total.Turnover..Rs..")

for(v in vars){
  cat("\nADF Test for:", v, "\n")
  print(adf.test(weekly_data_hdfc[[v]]))
}
diff_open_hdfc  <- diff(weekly_data_hdfc$Open.Price)
diff_close_hdfc <- diff(weekly_data_hdfc$Close.Price)
diff_high_hdfc  <- diff(weekly_data_hdfc$High.Price)
diff_low_hdfc   <- diff(weekly_data_hdfc$Low.Price)
adf.test(diff_open_hdfc)
adf.test(diff_close_hdfc)
adf.test(diff_high_hdfc)
adf.test(diff_low_hdfc)
#################################################Seasonality check
decomp <- decompose(close_sbi_ts)
plot(decomp)
library(forecast)

nsdiffs(close_sbi_ts)

diff_close <- diff(close_sbi_ts)
acf(diff_close)
#library(forecast)

# For Turnover
nsdiffs(turnover_sbi_ts)

# For Shares
nsdiffs(shares_sbi_ts)
# Decompose Turnover
decomp_turnover <- decompose(turnover_sbi_ts)
plot(decomp_turnover)

# Decompose Shares
decomp_shares <- decompose(shares_sbi_ts)
plot(decomp_shares)
###################################################### Acf pacf for sbi_close price
# First difference
#diff_close <- diff(close_sbi_ts)

# ACF of differenced data
#acf(diff_close, main="ACF of Differenced Close Price")

# PACF of differenced data
#pacf(diff_close, main="PACF of Differenced Close Price")
# Load forecast package
#library(forecast)

# Fit ARIMA model
#model <- arima(x=close_sbi_ts, order = c(0,1,1))
#model
# Check residuals
#checkresiduals(model)
########## for normality check##Shapiro-Wilk Test
#shapiro.test(residuals(model))     
#qqnorm(residuals(model))  ################ q-q plot
#qqline(residuals(model), col="red")
##########################
#library(lmtest)
#
#res <- residuals(model)
#fit <- fitted(model)

# White test of heteroscedasticity
#bptest(res ~ fit + I(fit^2))
#### heteroscedasticity present

########### ARCH model################################
#Engle’s ARCH Test in R
library(FinTS)

# Apply ARCH test on ARIMA residuals
ArchTest(residuals(model))
Box.test(residuals(model)^2, lag = 20, type = "Ljung-Box")
acf(residuals(model)^2)

###################################################### Acf pacf for sbi_turn_over price
# First difference
#diff_close <- diff(turnover_sbi_ts )

# ACF of differenced data
acf(turnover_sbi_ts , main="ACF of turn over of sbi")

# PACF of turn over data
pacf(turnover_sbi_ts , main="PACF of turn over of sbi")
################################ total turn over for sbi####################
#model_2 <- arma(turnover_sbi_ts, order = c(2,0,1))
#model_2
#summary(model_2)
# Apply ARCH test on ARIMA residuals
#ArchTest(residuals(model_2))
####################################### share##################
#model_3<-arma(shares_sbi_ts, order=c(2,0,1))
#summary(model_3)
#ArchTest(residuals(model_3))
#checkresiduals(model_3)
########## for normality check##Shapiro-Wilk Test
shapiro.test(residuals(model_3))     
qqnorm(residuals(model_3))  ################ q-q plot
qqline(residuals(model), col="red")
########################################################  For hdfc
#############################################################
#################################################Seasonality check
decomp_close_hdfc <- decompose(close_hdfc_ts) #hdfc close##############################################
plot(decomp_close_hdfc )
library(forecast)

nsdiffs(close_hdfc_ts)

#library(forecast)

# For Turnover
nsdiffs(turnover_hdfc_ts)

# For Shares
nsdiffs(shares_hdfc_ts)

# Decompose Turnover
decomp_turnover_hdfc <- decompose(turnover_hdfc_ts)
plot(decomp_turnover_hdfc)
#Decompose share
decomp_shares_hdfc=decompose(shares_hdfc_ts)
plot(decomp_shares_hdfc)
# Decompose close for sbi
decomp_close_sbi <- decompose(close_sbi_ts) # for sbi
plot(decomp_close_sbi)
#Decompose turnover for sbi
decomp_turnover_sbi <- decompose(turnover_sbi_ts) # for sbi
plot(decomp_turnover_sbi)
# Decompose Shares for sbi
decomp_shares_sbi <- decompose(shares_sbi_ts) # for sbi
plot(decomp_shares_sbi)
###################################################### Acf pacf for sbi_turn_over price
###############################################################################################################
# # First difference
# #diff_close <- diff(turnover_sbi_ts )
# 
# # ACF of differenced data
# acf(turnover_hdfc_ts , main="ACF of turn over of sbi")
#                                                       #for hdfc 
# # PACF of turn over data
# pacf(turnover_hdfc_ts , main="PACF of turn over of sbi")
# ##############################################
# ###############################################
# model_4=arma(turnover_hdfc_ts, order=c(2,0,1))
# summary(model_4)
# ArchTest(residuals(model_4))
# model_5=arma(shares_hdfc_ts, order=c(2,0,1))
# summary(model_5)
# ArchTest(residuals(model_5))
# model_6=arima(x=close_hdfc_ts, order = c(0,1,1))
# model_6
# ArchTest(residuals(model_6))
######################################################################################################
##################### Fit SARIMA
# ACF of  data
acf(diff(close_sbi_ts) , main="ACF of closer of sbi")

# PACF of turn over data
pacf(diff(close_sbi_ts) , main="PACF of close of sbi")
#for sbi close
library(forecast)

#model
model_sbi_close <- Arima(close_sbi_ts,
                   order = c(0,1,1),
                   seasonal = c(0,1,1))

summary(model_sbi_close)
###### model diagnostics
checkresiduals(model_sbi_close)
qqnorm(residuals(model_sbi_close))  # for normality check
qqline(residuals(model_sbi_close), col="red")
library(lmtest)   # for check heteroscedasticity

res <- residuals(model_sbi_close)
fit <- fitted(model_sbi_close)

#  test of heteroscedasticity
bptest(res ~ fit + I(fit^2))
#  Arch test
ArchTest(residuals(model_sbi_close))# no arch effect
####### Forecast of sbi close#############
library(forecast)

forecast_close <- forecast(model_sbi_close, h = 260,level = 50)
# Time axis
year <- 2001 + (weekly_data_sbi$Week - 1)/52
future_year <- max(year) + (1:260)/52

# Extract values
pred_mean <- forecast_close$mean
upper_50 <- forecast_close$upper[,1]
lower_50 <- forecast_close$lower[,1]

# Plot actual data
plot(year, close_sbi_ts, type="l", col="blue", lwd=2,
     xlim=c(2001, max(year)+5),
     xlab="Year", ylab="Close Price",
     main="SBI Close Price Forecast (5 Years with Error Band)")

# Add shaded error band
polygon(c(future_year, rev(future_year)),
        c(upper_50, rev(lower_50)),
        col="green", border=NA)

# Add forecast line
lines(future_year, pred_mean, col="red", lwd=2)

# Legend
legend("topleft",
       legend=c("Actual","Forecast","50% Confidence Band"),
       col=c("blue","red","green"),
       lwd=2)
forecast_close_sbi=as.numeric(forecast_close$mean)
forecast_close_sbi
accuracy(ts(log(forecast_close_sbi)), ts(log(close_sbi_ts)))
#########################################  for turnover sbi###################
# ACF of  data
acf(turnover_sbi_ts , main="ACF of turnover of sbi")
#for hdfc 
# PACF of turn over data
pacf(turnover_sbi_ts , main="PACF of turnover of sbi")
#for sbi close
library(forecast)

# Example SARIMA(0,1,1)(0,1,1)[52]
model_sbi_turnover <- Arima(turnover_sbi_ts,
                         order = c(2,0,1),
                         seasonal = c(0,1,1))

summary(model_sbi_turnover)
###### model diagnostics
checkresiduals(model_sbi_turnover)
qqnorm(residuals(model_sbi_turnover))  # for normality check
qqline(residuals(model_sbi_turnover), col="red")
library(lmtest)   # for check heteroscedasticity

res <- residuals(model_sbi_turnover)
fit <- fitted(model_sbi_turnover)

#  test of heteroscedasticity
bptest(res ~ fit + I(fit^2))
#  Arch test
ArchTest(residuals(model_sbi_turnover))  # Arch effect present
########################### for share of sbi#######################################################
# ACF of  data
acf(shares_sbi_ts , main="ACF of shares of sbi")
#for hdfc 
# PACF of turn over data
pacf(shares_sbi_ts , main="PACF of shares of sbi")
#for sbi close
library(forecast)

# Example SARIMA(0,1,1)(0,1,1)[52]
model_sbi_shares <- Arima(shares_sbi_ts,
                            order = c(1,0,1),
                            seasonal = c(0,1,1))

summary(model_sbi_shares)
###### model diagnostics
checkresiduals(model_sbi_shares)
qqnorm(residuals(model_sbi_shares))  # for normality check
qqline(residuals(model_sbi_shares), col="red")
library(lmtest)   # for check heteroscedasticity

res <- residuals(model_sbi_shares)
fit <- fitted(model_sbi_shares)

#  test of heteroscedasticity
bptest(res ~ fit + I(fit^2))
#  Arch test
ArchTest(residuals(model_sbi_shares))  #arch effect present
#######################################################
########################################################### for close price of hdfc
# ACF of  data
acf(diff(close_hdfc_ts) , main="ACF of closer of hdfc")
#for hdfc 
# PACF of turn over data
pacf(diff(close_hdfc_ts) , main="PACF of close of hdfc")
#for hdfc close
library(forecast)

# Example SARIMA(0,1,1)(0,1,1)[52]
model_hdfc_close <- Arima(close_hdfc_ts,
                         order = c(0,1,1),
                         seasonal = c(0,1,1))

summary(model_hdfc_close)
###### model diagnostics
checkresiduals(model_hdfc_close)
qqnorm(residuals(model_hdfc_close))  # for normality check
qqline(residuals(model_hdfc_close), col="red")
library(lmtest)   # for check heteroscedasticity

res <- residuals(model_hdfc_close)
fit <- fitted(model_hdfc_close)

#  test of heteroscedasticity
bptest(res ~ fit + I(fit^2))
#  Arch test
ArchTest(residuals(model_hdfc_close))
#Forecat for hdfc close##################################
library(forecast)

forecast_close_hdfc <- forecast(model_hdfc_close, h = 260,level = 50)
# Time axis
year <- 2001 + (weekly_data_hdfc$Week - 1)/52
future_year <- max(year) + (1:260)/52

# Extract values
pred_mean_hdfc <- forecast_close_hdfc$mean
upper_50 <- forecast_close_hdfc$upper[,1]
lower_50 <- forecast_close_hdfc$lower[,1]

# Plot actual data
plot(year, close_hdfc_ts, type="l", col="blue", lwd=2,
     xlim=c(2001, max(year)+5),
     xlab="Year", ylab="Close Price hdfc",
     main="HDFC Close Price Forecast (5 Years with Error Band)")

# Add shaded error band
polygon(c(future_year, rev(future_year)),
        c(upper_50, rev(lower_50)),
        col="green", border=NA)

# Add forecast line
lines(future_year, pred_mean_hdfc, col="red", lwd=2)

# Legend
legend("topleft",
       legend=c("Actual","Forecast","50% Confidence Band"),
       col=c("blue","red","green"),
       lwd=2)
forecast_close_hdfc=as.numeric(forecast_close_hdfc$mean)
forecast_close_hdfc
accuracy(ts(log(forecast_close_hdfc)), ts(log(close_hdfc_ts)))
########################################## for turn over of hdfc################
# ACF of  data
acf(turnover_hdfc_ts , main="ACF of turnover of hdfc")
#for hdfc 
# PACF of turn over data
pacf(turnover_hdfc_ts , main="PACF of turnover of hdfc")
#for sbi close
library(forecast)
turnover_hdfc_ts_log=log(turnover_hdfc_ts)
# Example SARIMA(0,1,1)(0,1,1)[52]
model_hdfc_turnover <- Arima(turnover_hdfc_ts_log,
                            order = c(1,0,1),
                            seasonal = c(0,1,1))

summary(model_hdfc_turnover)
###### model diagnostics
checkresiduals(model_hdfc_turnover)
qqnorm(residuals(model_hdfc_turnover))  # for normality check
qqline(residuals(model_hdfc_turnover), col="red")
library(lmtest)   # for check heteroscedasticity

res <- residuals(model_hdfc_turnover)
fit <- fitted(model_hdfc_turnover)

#  test of heteroscedasticity
bptest(res ~ fit + I(fit^2))
#  Arch test
ArchTest(residuals(model_hdfc_turnover))
################### fit GARCH model#################################################
library(rugarch)


# seasonal differencing
#turnover_diff <- diff(turnover_log, lag = 52)
spec <- ugarchspec(
  variance.model = list(model = "eGARCH", garchOrder = c(1,1)),
  mean.model = list(armaOrder = c(1,1),includ.mean=TRUE))  # from SARIMA (ignore differencing)



garch_model_turn_hdfc <- ugarchfit(
  spec = spec,
  data = turnover_hdfc_ts_log,solver = "hybrid"
)
#plot(garch_model,which=3)
summary(garch_model_turn_hdfc)
infocriteria(garch_model_turn_hdfc)
coef(garch_model_turn_hdfc)
############ again check the arch effect
res_final_hdfc_turnover <- residuals(garch_model_turn_hdfc, standardize=TRUE)
library(FinTS)

ArchTest(res_final_hdfc_turnover)
###################################### FORECAST
# ===============================
# 5. Forecast for 5 years
# ===============================
forecast_5yr_turn_hdfc <- ugarchforecast(
  garch_model_turn_hdfc,
  n.ahead = 260   # 5 years (weekly data)
)

# ===============================
# 6. Extract forecast
# ===============================

# Mean forecast (log scale)
pred_turn_hdfc_log <- as.numeric(fitted(forecast_5yr_turn_hdfc))
# Volatility forecast
vol_forecast_turn_hdfc <- as.numeric(sigma(forecast_5yr_turn_hdfc))
upper <- (pred_turn_hdfc_log + .674 * vol_forecast_turn_hdfc)
lower <- (pred_turn_hdfc_log - .674 * vol_forecast_turn_hdfc)


#pred_mean <- exp(pred_log + 0.5 * vol_forecast^2)
# Convert to original scale
#pred_orig <- exp(pred_log)

pred_turn_hdfc_log
year <- 2001 + (weekly_data_hdfc$Week - 1)/52
plot(year, turnover_hdfc_ts_log, type="l", col="blue", lwd=2,
     xlim=c(2001, max(year)+5),
     xlab="Year", ylab="Turnover",
     main="HDFC Turnover Forecast with Confidence Band")

future_year <- max(year) + (1:260)/52

# Add shaded confidence band
polygon(c(future_year, rev(future_year)),
        c(upper, rev(lower)),
        col="green", border=NA)

# Mean forecast
lines(future_year, pred_turn_hdfc_log, col="red", lwd=2)

legend("bottomright",
       legend=c("Actual","Forecast","Confidence Band"),
       col=c("blue","red","green"),
       lwd=2)
accuracy(ts(pred_turn_hdfc_log), ts(turnover_hdfc_ts_log))
#Actual forecast value
pred_actual_turn_hdfc=exp(pred_turn_hdfc_log)
pred_actual_turn_hdfc


########################################## share for hdfc##################
# ACF of  data
acf(shares_hdfc_ts , main="ACF of shares of hdfc")
#for hdfc 
# PACF of turn over data
pacf(shares_hdfc_ts , main="PACF of shares of hdfc")

library(forecast)

# Example SARIMA(0,1,1)(0,1,1)[52]
shares_hdfc_ts_log=log(shares_hdfc_ts)
model_hdfc_shares <- Arima(shares_hdfc_ts_log,
                          order = c(1,0,1),
                          seasonal = c(0,1,1))

summary(model_hdfc_shares)
###### model diagnostics
checkresiduals(model_hdfc_shares)
qqnorm(residuals(model_hdfc_shares))  # for normality check
qqline(residuals(model_hdfc_shares), col="red")
library(lmtest)   # for check heteroscedasticity

res <- residuals(model_hdfc_shares)
fit <- fitted(model_hdfc_shares)

#  test of heteroscedasticity
bptest(res ~ fit + I(fit^2))
#  Arch test
ArchTest(residuals(model_hdfc_shares))
############## Fit GARCH model####################################

spec <- ugarchspec(
  variance.model = list(model = "eGARCH", garchOrder = c(1,1)),
  mean.model = list(armaOrder = c(2,1),includ.mean=TRUE))  # from SARIMA (ignore differencing)



garch_model_shares_hdfc <- ugarchfit(
  spec = spec,
  data = shares_hdfc_ts_log,solver = "hybrid"
)

summary(garch_model_shares_hdfc)
infocriteria(garch_model_shares_hdfc)
coef(garch_model_shares_hdfc)
############ again check the arch effect
res_final_hdfc_share <- residuals(garch_model_shares_hdfc, standardize=TRUE)
library(FinTS)

ArchTest(res_final_hdfc_share)
###################################### FORECAST################################################
# 5. Forecast for 5 years
# ===============================
forecast_5yr_shares_hdfc <- ugarchforecast(
  garch_model_shares_hdfc,
  n.ahead = 260   # 5 years (weekly data)
)

# ===============================
# 6. Extract forecast
# ===============================

# Mean forecast (log scale)
pred_shares_hdfc_log <- as.numeric(fitted(forecast_5yr_shares_hdfc))

# Volatility forecast
vol_forecast_shares_hdfc <- as.numeric(sigma(forecast_5yr_shares_hdfc))
upper <- (pred_shares_hdfc_log + .674 * vol_forecast_shares_hdfc)
lower <- (pred_shares_hdfc_log - .674 * vol_forecast_shares_hdfc)
# Convert to original scale
#pred_orig <- exp(pred_log)

pred_shares_hdfc_log
year <- 2001 + (weekly_data_hdfc$Week - 1)/52
plot(year, shares_hdfc_ts_log, type="l", col="blue", lwd=2,
     xlim=c(2001, 2032),
     xlab="Year", ylab="Shares",
     main="HDFC Shares Forecast with Confidence Band")

future_year <- max(year) + (1:260)/52

# Add shaded confidence band
polygon(c(future_year, rev(future_year)),
        c(upper, rev(lower)),
        col="green", border=NA)

# Mean forecast
lines(future_year, pred_shares_hdfc_log, col="red", lwd=2)

legend("bottomright",
       legend=c("Actual","Forecast","Confidence Band"),
       col=c("blue","red","green"),
       lwd=2)
accuracy(ts(pred_shares_hdfc_log), ts(shares_hdfc_ts_log))
#Actual forecast value
pred_actual_shares_hdfc=exp(pred_shares_hdfc_log)
pred_actual_shares_hdfc
########box value 
pred_actual_shares_hdfc_box=round(pred_actual_shares_hdfc)
pred_actual_shares_hdfc_box

##################### arch effect check for original data
ArchTest(turnover_hdfc_ts)
ArchTest(shares_hdfc_ts)
ArchTest(turnover_sbi_ts)
ArchTest(shares_sbi_ts)
ArchTest(log(close_hdfc_ts))
ArchTest(log(close_sbi_ts))
############################# Fit arch #############################################################
library(rugarch)
turnover_log <- log(turnover_sbi_ts)

# seasonal differencing
#turnover_diff <- diff(turnover_log, lag = 52)
spec <- ugarchspec(
  variance.model = list(model = "eGARCH", garchOrder = c(1,1)),
  mean.model = list(armaOrder = c(1,1),includ.mean=TRUE))  # from SARIMA (ignore differencing)
  


garch_model <- ugarchfit(
  spec = spec,
  data = turnover_log,solver = "hybrid"
)
#plot(garch_model,which=3)
summary(garch_model)
infocriteria(garch_model)
coef(garch_model)
############ again check the arch effect
res_final_sbi_turnover <- residuals(garch_model, standardize=TRUE)
library(FinTS)

ArchTest(res_final_sbi_turnover)
###################################### FORECAST
# ===============================
# 5. Forecast for 5 years
# ===============================
forecast_5yr <- ugarchforecast(
  garch_model,
  n.ahead = 260   # 5 years (weekly data)
)

# ===============================
# 6. Extract forecast
# ===============================

# Mean forecast (log scale)
pred_log <- as.numeric(fitted(forecast_5yr))
# Volatility forecast
vol_forecast <- as.numeric(sigma(forecast_5yr))
upper <- (pred_log + .674 * vol_forecast)
lower <- (pred_log - .674 * vol_forecast)


#pred_mean <- exp(pred_log + 0.5 * vol_forecast^2)
# Convert to original scale
#pred_orig <- exp(pred_log)

pred_log
year <- 2001 + (weekly_data_sbi$Week - 1)/52
plot(year, turnover_log, type="l", col="blue", lwd=2,
     xlim=c(2001, max(year)+5),
     xlab="Year", ylab="Turnover",
     main="SBI Turnover Forecast with Confidence Band")

future_year <- max(year) + (1:260)/52

# Add shaded confidence band
polygon(c(future_year, rev(future_year)),
        c(upper, rev(lower)),
        col="green", border=NA)

# Mean forecast
lines(future_year, pred_log, col="red", lwd=2)

legend("bottomright",
       legend=c("Actual","Forecast","Confidence Band"),
       col=c("blue","red","green"),
       lwd=2)
accuracy(ts(pred_log), ts(turnover_log))
#Actual forecast value
pred_actual=exp(pred_log)
pred_actual
# ===========================================================================================================


################################## SBI share arch fit#################################################
shares_log=(log(shares_sbi_ts))
spec <- ugarchspec(
  variance.model = list(model = "eGARCH", garchOrder = c(1,1)),
  mean.model = list(armaOrder = c(1,1),includ.mean=TRUE))  # from SARIMA (ignore differencing)



garch_model_shares <- ugarchfit(
  spec = spec,
  data = shares_log,solver = "hybrid"
)

summary(garch_model_shares)
infocriteria(garch_model_shares)
coef(garch_model_shares)
############ again check the arch effect
res_final_sbi_share <- residuals(garch_model_shares, standardize=TRUE)
library(FinTS)

ArchTest(res_final_sbi_share)
###################################### FORECAST################################################
# 5. Forecast for 5 years
# ===============================
forecast_5yr_shares <- ugarchforecast(
  garch_model_shares,
  n.ahead = 260   # 5 years (weekly data)
)

# ===============================
# 6. Extract forecast
# ===============================

# Mean forecast (log scale)
pred_shares_log <- as.numeric(fitted(forecast_5yr_shares))

# Volatility forecast
vol_forecast <- as.numeric(sigma(forecast_5yr_shares))
upper <- (pred_shares_log + .674 * vol_forecast)
lower <- (pred_shares_log - .674 * vol_forecast)
# Convert to original scale
#pred_orig <- exp(pred_log)

pred_shares_log

plot(year, shares_log, type="l", col="blue", lwd=2,
     xlim=c(2001, 2032),
     xlab="Year", ylab="Shares",
     main="SBI Shares Forecast with Confidence Band")

future_year <- max(year) + (1:260)/52

# Add shaded confidence band
polygon(c(future_year, rev(future_year)),
        c(upper, rev(lower)),
        col="green", border=NA)

# Mean forecast
lines(future_year, pred_shares_log, col="red", lwd=2)

legend("bottomright",
       legend=c("Actual","Forecast","Confidence Band"),
       col=c("blue","red","green"),
       lwd=2)
accuracy(ts(pred_shares_log), ts(shares_log))
#Actual forecast value
pred_actual_shares=exp(pred_shares_log)
pred_actual_shares
########box value 
pred_actual_shares_box=round(pred_actual_shares)
pred_actual_shares_box
###==========================================================================

###################################
# =====================================================
# EGARCH FORECAST WITH YEAR AXIS (2001–2030)
# WEEKLY SBI DATA
# =====================================================

library(rugarch)
library(FinTS)

# -----------------------------------------------------
# 1. LOG RETURNS
# -----------------------------------------------------

shares_ret <- diff(log(shares_sbi_ts))
shares_ret <- na.omit(shares_ret)

# -----------------------------------------------------
# 2. EGARCH MODEL
# -----------------------------------------------------

spec <- ugarchspec(
  
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1,1)
  ),
  
  mean.model = list(
    armaOrder = c(1,1),
    include.mean = TRUE
  ),
  
  distribution.model = "std"
)

# -----------------------------------------------------
# 3. FIT MODEL
# -----------------------------------------------------

garch_model <- ugarchfit(
  spec = spec,
  data = shares_ret,
  solver = "hybrid"
)

# -----------------------------------------------------
# 4. FORECAST 5 YEARS (260 WEEKS)
# -----------------------------------------------------

n_forecast <- 260

forecast <- ugarchforecast(
  garch_model,
  n.ahead = n_forecast
)

# -----------------------------------------------------
# 5. EXTRACT RETURNS & VOLATILITY
# -----------------------------------------------------

forecast_ret <- as.numeric(fitted(forecast))

forecast_sigma <- as.numeric(sigma(forecast))

# -----------------------------------------------------
# 6. CONVERT RETURNS TO PRICE FORECAST
# -----------------------------------------------------

last_price <- as.numeric(tail(shares_sbi_ts,1))

forecast_price <- numeric(n_forecast)

forecast_price[1] <- last_price *
  exp(forecast_ret[1])

for(i in 2:n_forecast) {
  
  forecast_price[i] <- forecast_price[i-1] *
    exp(forecast_ret[i])
}

# -----------------------------------------------------
# 7. ERROR BANDS
# -----------------------------------------------------

upper_band <- forecast_price *
  exp(1.96 * forecast_sigma)

lower_band <- forecast_price *
  exp(-1.96 * forecast_sigma)

# -----------------------------------------------------
# 8. CREATE YEAR INDEX
# -----------------------------------------------------

# Suppose actual data starts in 2001
start_year <- 2001

# Total actual observations
n_actual <- length(shares_sbi_ts)

# Weekly frequency
freq <- 52

# Actual years
actual_years <- seq(
  from = start_year,
  by = 1/freq,
  length.out = n_actual
)

# Forecast years
forecast_years <- seq(
  from = tail(actual_years,1) + 1/freq,
  by = 1/freq,
  length.out = n_forecast
)

# -----------------------------------------------------
# 9. PLOT
# -----------------------------------------------------

plot(actual_years,
     shares_sbi_ts,
     
     type = "l",
     col = "black",
     lwd = 2,
     
     xlim = c(2001, 2030),
     
     ylim = range(c(shares_sbi_ts,
                    lower_band,
                    upper_band)),
     
     xlab = "Year",
     ylab = "SBI Share Price",
     
     main = "SBI Share Price Forecast (2001–2030)")

# Error band
polygon(
  c(forecast_years,
    rev(forecast_years)),
  
  c(upper_band,
    rev(lower_band)),
  
  col = rgb(0,0,1,0.2),
  border = NA
)

# Forecast line
lines(forecast_years,
      forecast_price,
      col = "blue",
      lwd = 2)

# Actual line
lines(actual_years,
      shares_sbi_ts,
      col = "black",
      lwd = 2)

# Forecast separator
#abline(v = tail(actual_years,1),
       #col = "red",
      # lty = 2,
     # lwd = 2)



# Legend
legend("topleft",
       
       legend = c("Actual",
                  "Forecast",
                  "95% Confidence Band"),
       
       col = c("black",
               "blue",
               rgb(0,0,1,0.2)),
       
       lwd = c(2,2,10),
       
       bty = "n")
aic_value <- infocriteria(garch_model)[1]

print(aic_value)

# -----------------------------------------------------
# 10. FINAL FORECAST VALUE
# -----------------------------------------------------

cat("\n")
cat("Forecasted SBI Price in 2030 = ",
    round(tail(forecast_price,1),2),
    "\n")
# ================================================================================================
#Forecast of sbi close price
# save forecast close price for SBI and HDFC
# Convert to data frame with column name "Forecast"
df <- data.frame(Forecast = forecast_close_hdfc)

# File path
file_path <- "C:/Users/Sougata/Desktop/MSC_Project/hdfc_forecast.csv"

# Write CSV
write.csv(df, file_path, row.names = FALSE)
####################################################
df <- data.frame(Forecast = forecast_close_sbi)

# File path
file_path <- "C:/Users/Sougata/Desktop/MSC_Project/sbi_forecast.csv"

# Write CSV
write.csv(df, file_path, row.names = FALSE)

########################### SBI TURNOVE FINAL FIT
library(rugarch)
library(FinTS)

# -----------------------------------------------------
# 1. LOG RETURNS
# -----------------------------------------------------

turnover_ret <- diff(log(turnover_sbi_ts))
turnover_ret <- na.omit(turnover_ret)

# -----------------------------------------------------
# 2. EGARCH MODEL
# -----------------------------------------------------

spec <- ugarchspec(
  
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1,1)
  ),
  
  mean.model = list(
    armaOrder = c(1,1),
    include.mean = TRUE
  ),
  
  distribution.model = "std"
)

# -----------------------------------------------------
# 3. FIT MODEL
# -----------------------------------------------------

garch_model <- ugarchfit(
  spec = spec,
  data = turnover_ret,
  solver = "hybrid"
)

# -----------------------------------------------------
# 4. FORECAST 5 YEARS (260 WEEKS)
# -----------------------------------------------------

n_forecast <- 260

forecast <- ugarchforecast(
  garch_model,
  n.ahead = n_forecast
)

# -----------------------------------------------------
# 5. EXTRACT RETURNS & VOLATILITY
# -----------------------------------------------------

forecast_ret <- as.numeric(fitted(forecast))

forecast_sigma <- as.numeric(sigma(forecast))

# -----------------------------------------------------
# 6. CONVERT RETURNS TO PRICE FORECAST
# -----------------------------------------------------

last_price <- as.numeric(tail(turnover_sbi_ts,1))

forecast_price <- numeric(n_forecast)

forecast_price[1] <- last_price *
  exp(forecast_ret[1])

for(i in 2:n_forecast) {
  
  forecast_price[i] <- forecast_price[i-1] *
    exp(forecast_ret[i])
}

# -----------------------------------------------------
# 7. ERROR BANDS
# -----------------------------------------------------

upper_band <- forecast_price *
  exp(1.96 * forecast_sigma)

lower_band <- forecast_price *
  exp(-1.96 * forecast_sigma)

# -----------------------------------------------------
# 8. CREATE YEAR INDEX
# -----------------------------------------------------

# Suppose actual data starts in 2001
start_year <- 2001

# Total actual observations
n_actual <- length(turnover_sbi_ts)

# Weekly frequency
freq <- 52

# Actual years
actual_years <- seq(
  from = start_year,
  by = 1/freq,
  length.out = n_actual
)

# Forecast years
forecast_years <- seq(
  from = tail(actual_years,1) + 1/freq,
  by = 1/freq,
  length.out = n_forecast
)

# -----------------------------------------------------
# 9. PLOT
# -----------------------------------------------------

plot(actual_years,
     turnover_sbi_ts,
     
     type = "l",
     col = "black",
     lwd = 2,
     
     xlim = c(2001, 2030),
     
     ylim = range(c(turnover_sbi_ts,
                    lower_band,
                    upper_band)),
     
     xlab = "Year",
     ylab = "SBI turnover",
     
     main = "SBI turnover  Forecast (2001–2030)")

# Error band
polygon(
  c(forecast_years,
    rev(forecast_years)),
  
  c(upper_band,
    rev(lower_band)),
  
  col = rgb(0,0,1,0.2),
  border = NA
)

# Forecast line
lines(forecast_years,
      forecast_price,
      col = "blue",
      lwd = 2)

# Actual line
lines(actual_years,
      turnover_sbi_ts,
      col = "black",
      lwd = 2)

# Forecast separator
#abline(v = tail(actual_years,1),
#col = "red",
# lty = 2,
# lwd = 2)



# Legend
legend("topleft",
       
       legend = c("Actual",
                  "Forecast",
                  "95% Confidence Band"),
       
       col = c("black",
               "blue",
               rgb(0,0,1,0.2)),
       
       lwd = c(2,2,10),
       
       bty = "n")
aic_value <- infocriteria(garch_model)[1]

print(aic_value)
############################################ sbi colse fit

library(rugarch)
library(FinTS)

# -----------------------------------------------------
# 1. LOG RETURNS
# -----------------------------------------------------

close_ret <- diff(log(close_sbi_ts))
close_ret <- na.omit(close_ret)

# -----------------------------------------------------
# 2. EGARCH MODEL
# -----------------------------------------------------

spec <- ugarchspec(
  
  variance.model = list(
    model = "eGARCH",
    garchOrder = c(1,1)
  ),
  
  mean.model = list(
    armaOrder = c(1,1),
    include.mean = TRUE
  ),
  
  distribution.model = "std"
)

# -----------------------------------------------------
# 3. FIT MODEL
# -----------------------------------------------------

garch_model <- ugarchfit(
  spec = spec,
  data = close_ret,
  solver = "hybrid"
)

# -----------------------------------------------------
# 4. FORECAST 5 YEARS (260 WEEKS)
# -----------------------------------------------------

n_forecast <- 260

forecast <- ugarchforecast(
  garch_model,
  n.ahead = n_forecast
)

# -----------------------------------------------------
# 5. EXTRACT RETURNS & VOLATILITY
# -----------------------------------------------------

forecast_ret <- as.numeric(fitted(forecast))

forecast_sigma <- as.numeric(sigma(forecast))

# -----------------------------------------------------
# 6. CONVERT RETURNS TO PRICE FORECAST
# -----------------------------------------------------

last_price <- as.numeric(tail(close_sbi_ts,1))

forecast_price <- numeric(n_forecast)

forecast_price[1] <- last_price *
  exp(forecast_ret[1])

for(i in 2:n_forecast) {
  
  forecast_price[i] <- forecast_price[i-1] *
    exp(forecast_ret[i])
}

# -----------------------------------------------------
# 7. ERROR BANDS
# -----------------------------------------------------

upper_band <- forecast_price *
  exp(1.96 * forecast_sigma)

lower_band <- forecast_price *
  exp(-1.96 * forecast_sigma)

# -----------------------------------------------------
# 8. CREATE YEAR INDEX
# -----------------------------------------------------

# Suppose actual data starts in 2001
start_year <- 2001

# Total actual observations
n_actual <- length(close_sbi_ts)

# Weekly frequency
freq <- 52

# Actual years
actual_years <- seq(
  from = start_year,
  by = 1/freq,
  length.out = n_actual
)

# Forecast years
forecast_years <- seq(
  from = tail(actual_years,1) + 1/freq,
  by = 1/freq,
  length.out = n_forecast
)

# -----------------------------------------------------
# 9. PLOT
# -----------------------------------------------------

plot(actual_years,
     close_sbi_ts,
     
     type = "l",
     col = "black",
     lwd = 2,
     
     xlim = c(2001, 2030),
     
     ylim = range(c(close_sbi_ts,
                    lower_band,
                    upper_band)),
     
     xlab = "Year",
     ylab = "SBI close price",
     
     main = "SBI close price  Forecast (2001–2030)")

# Error band
polygon(
  c(forecast_years,
    rev(forecast_years)),
  
  c(upper_band,
    rev(lower_band)),
  
  col = rgb(0,0,1,0.2),
  border = NA
)

# Forecast line
lines(forecast_years,
      forecast_price,
      col = "blue",
      lwd = 2)

# Actual line
lines(actual_years,
      turnover_sbi_ts,
      col = "black",
      lwd = 2)

# Forecast separator
#abline(v = tail(actual_years,1),
#col = "red",
# lty = 2,
# lwd = 2)



# Legend
legend("topleft",
       
       legend = c("Actual",
                  "Forecast",
                  "95% Error Band"),
       
       col = c("black",
               "blue",
               rgb(0,0,1,0.2)),
       
       lwd = c(2,2,10),
       
       bty = "n")
aic_value <- infocriteria(garch_model)[1]

print(aic_value)
#####################
nsdiffs(close_sbi_ts,test="ch")
library(uroot)

