
library(astsa)
library(forecast)
library(zoo)
# 1.Xác định mô hình
data <- read.csv("D:/TH_du_bao/electric-demand-australia.csv")
data$date <- as.Date(data$date)
demand <- ts(data$demand,start = c(2015,1), frequency = 365)
# chia train-test 
train <- window(demand, end = c(2018,365))
test  <- window(demand, start = c(2019,1), end = c(2019,365))
# Ve do thi du lieu
plot(train, col='dodgerblue', type='l', lwd=1.5, ylab='MWh', xlab='Year', main='Electricity demand of a state in Australia 01/01/2015 - 31/12/2018 ')

# Sai phan bac 1
d_demand<- diff(train)
# Ve do thi chuoi sai phan
plot(d_demand, col='dodgerblue', type='l', lwd=1.5, ylab='MWh', xlab='Year',
     main='Differenced Electricity Demand')
# Ve duong trung binh 
abline(h=mean(d_demand), col='red3', type='l', typ=2, lwd =1.5)

# Xet ham ACF và PACF cua sai phan bac 1
acf2(d_demand,400)

# Sai phan bac 1, loai bo mua vu tuan
d7_demand<- diff(train,lag=7)
acf2(d7_demand,lag=400)

# Thu mo hinh
sarima(train, 1,1,1,0,1,1,7)

# Sai phan bac 2, loai bo chu ky tuan va nam
dd_demand<- diff(d7_demand,lag=365)
acf2(dd_demand,800)

#------------------------------------------
# 2.Kiểm tra biến ngoại sinh

# Tao ma tran bien ngoai sinh
sub <- data[data$date >= "2015-01-01" &
              data$date <= "2018-12-31", ]
X <- sub[, c("min_temperature","max_temperature","solar_exposure","rainfall","school_day","holiday")]
# Chuyen bien phan loai sang nhi phan
X$school_day <- ifelse(X$school_day == "Y", 1, 0)
X$holiday    <- ifelse(X$holiday == "Y", 1, 0)
# Xu ly gia tri thieu (NA) cho bien lien tuc
X$solar_exposure <- na.locf(na.approx(X$solar_exposure,
                                      na.rm=FALSE))
X$rainfall      <- na.locf(na.approx(X$rainfall, na.rm=FALSE))
#Chuyen X thanh ma tran
X <- as.matrix(X)

# 2.1 Khảo sát biến ngoại sinh theo mùa tuần
train_weekly <- ts(sub$demand, frequency=7)
# chuyen ve numeric
X <- as.data.frame(X)
X[] <- lapply(X, function(x) as.numeric(as.character(x)))
X <- as.matrix(X)
X_s <- diff(X, lag = 7)
demand_s <- diff(train_weekly, lag = 7)
# Uoc luong mo hinh SARIMAX
fit_X <- sarima(demand_s,xreg = X_s,
                p=1, d=1, q=1,
                P=0, D=0, Q=1, S=7 )

#Mô hình SARIMAX biến ngoại sinh có ý nghĩa
# Tao X chi gom cac bien co y nghia
X_sig <- sub[, c("max_temperature","solar_exposure","holiday")]
X_sig <- as.data.frame(X_sig)
# Ma hoa bien nhi phan
X_sig$holiday    <- ifelse(X_sig$holiday == "Y", 1, 0)
# Xu ly gia tri thieu
X_sig$solar_exposure <- na.approx(X_sig$solar_exposure, na.rm = FALSE)
X_sig$solar_exposure <- na.locf(na.approx(X_sig$solar_exposure, na.rm=FALSE))
# Chuyen sang numeric (holiday thuong là factor)
X_sig[] <- lapply(X_sig, function(x) as.numeric(as.character(x)))
# Loai bo cac dong con NA
keep <- complete.cases(X_sig)
demand_sig <- train_weekly[keep]
X2 <- as.matrix(X_sig[keep, ])
# Uoc luong mo hinh SARIMAX
fit_final <- sarima(demand_sig,
                    p = 1, d = 1, q = 1,
                    P = 0, D = 1, Q = 1, S = 7,
                    xreg = X2)

# 2.2 Khảo sát biến ngoại sinh theo chu kỳ tuần và năm (mô hình SARIMA và Fouier)

#Xác định bậc Fourier (K)
# Fourier bac 2
fit2 <- Arima(train, order=c(1,1,1),              
              seasonal=list(order=c(0,1,1), period=7),
              xreg=fourier(train, K=2))
# Fourier bac 3
fit3 <- Arima(train, order=c(1,1,1),
              seasonal=list(order=c(0,1,1), period=7),
              xreg=fourier(train, K=3))
# Fourier bac 4
fit4 <- Arima(train, order=c(1,1,1),
              seasonal=list(order=c(0,1,1), period=7),
              xreg=fourier(train, K=4))

AIC(fit2, fit3, fit4)

X_train <- X[1:length(train), ]
fit_full <- Arima(
  train,
  order = c(1,1,1),
  seasonal = list(order = c(0,1,1), period = 7),
  xreg = cbind(fourier(train, K=4), X_train)
)

AIC(fit4, fit_full)

#-----------------------------------
# 3.Tách và biểu diễn thành phần mùa tuần và mùa năm

# 3.1 Tách thành phần mùa năm
K <- 4
# Fourier terms dung trong mo hinh
fourier_year <- fourier(train, K = K)
# Lay he so Fourier (2K he so cuoi)
coef_year <- tail(coef(fit4), 2*K)
# Thanh phan mua nam
yearly_season <- ts(
  as.numeric(fourier_year %*% coef_year),
  start = start(train),
  frequency = frequency(train)
)
# Dich len quanh muc trung binh de so sanh
yearly_season_shift <- yearly_season + mean(train, na.rm = TRUE)

# 3.2 Tách thành phần mùa tuần
# Xac dinh thu trong tuan
dow <- cycle(ts(demand, frequency = 7))
# Tinh hieu ung trung binh theo tung ngay trong tuan
fitted_total <- fitted(fit4)
weekly_pattern <- tapply(
  fitted_total,
  dow,
  mean,
  na.rm = TRUE
)
# Gan hieu ung tuan cho tung thoi điem
weekly_season <- weekly_pattern[dow]
# Chuyen thanh doi tuong chuoi thoi gian
weekly_season <- ts(
  weekly_season,
  start = start(demand),
  frequency = 365
)

# 3.3 Biểu diễn thành phần mùa tuần và mùa năm
# Bo cuc do thi
par(mfrow = c(3,1), mar = c(3,4,3,2))

# Do thi du lieu
plot(train,
     col = "skyblue", lwd = 1.2,
     main = "Observed electricity demand",
     ylab = "MWh",
     xlab = "")

# Do thi hieu ung mua theo tuan
plot(1:7, weekly_pattern,
     type = "b", pch = 19,
     col = "orange3", lwd = 2,
     xaxt = "n",
     xlab = "Day of week",
     ylab = "MWh",
     main = "Average weekly seasonality")
# Gan nhan thu trong tuan
axis(1, at = 1:7,labels = c("Mon","Tue","Wed","Thu","Fri","Sat","Sun"))
# Duong trung binh
abline(h = mean(weekly_pattern), lty = 2, col = "gray60")

# Do thi hieu ung mua theo nam
plot(yearly_season_shift,
     col = "red3", lwd = 2,
     main = paste("Yearly seasonality (Fourier, K =", K, ")"),
     ylab = "MWh",xlab = "Time")

# Khoi phuc che do ve mac dinh
par(mfrow = c(1,1))

#-------------------------------------------

# 4.Dự báo nhu cầu sử dụng điện giai đoạn 1/1/2019 - 31/12/2019
# Tao bien ngoai sinh Fourier cho 365 ngay tuong lai
xreg_future <- fourier(train, K = K, h = 365)

# 4.1 Du bao 365 ngay voi mo hinh da fit
fc <- forecast(fit4, xreg = xreg_future, h = 365)

# Ve khoang tin cay 95%
plot(fc,
     level = 95,
     main  = "365-day Forecast with Weekly and Yearly Seasonality",
     ylab  = "MWh",
     xlab  = "Thời gian")
grid(8, 8, lty = 2, col = "darkgreen")

# Trich xuat khoang tin cay 95% 
forecast_95 <- cbind(
  mean    = fc$mean,
  lower95 = fc$lower[, "95%"],
  upper95 = fc$upper[, "95%"]
)

# Chuyen thanh data frame kèm ngày tháng
forecast_df <- data.frame(
  Date    = seq.Date(from = as.Date("2019-01-01"),
                     by   = "day",
                     length.out = length(fc$mean)),
  Mean    = as.numeric(forecast_95[, "mean"]),
  Lower95 = as.numeric(forecast_95[, "lower95"]),
  Upper95 = as.numeric(forecast_95[, "upper95"])
)

# Xuat file CSV
write.csv(forecast_df,
          "D:/TH_du_bao/forecast_confidence_95.csv",
          row.names = FALSE)
# 4.2 Tính sai số dự báo
errors <- accuracy(fc$mean, test)
errors

# 4.3 Vẽ đồ thị testing data và predicted values trên cùng time plot

# Giới hạn trục tung
ymin <- min(
  as.numeric(test),
  as.numeric(fc$mean),
  as.numeric(fc$lower[, "95%"]),
  as.numeric(fc$upper[, "95%"])
) - 20000

ymax <- max(
  as.numeric(test),
  as.numeric(fc$mean),
  as.numeric(fc$lower[, "95%"]),
  as.numeric(fc$upper[, "95%"])
) + 20000
# Vẽ đồ thị testing data
ts.plot(test,
        fc$mean,
        col = c("dodgerblue", "red3"),
        lwd = c(1.5, 2),
        lty = c(1, 2),
        ylab = "MWh",
        main = "Testing data and predicted values 2019",
        ylim = c(ymin, ymax))
# Vẽ khoảng tin cậy 95%
lines(fc$lower[, "95%"], col = "green4", lty = 3)
lines(fc$upper[, "95%"], col = "green4", lty = 3)
# Ghi chú
legend('topleft',legend = c("Actual (testing)", "Forecast", "95% CI"),
       col = c("dodgerblue", "red3", "green4"),lwd = c(1.5, 2, 1.5),lty = c(1, 2, 3),
       bty = "n",x.intersp = 0.2, y.intersp = 1 ,text.width = 0.5, border=NULL, cex=0.8)

