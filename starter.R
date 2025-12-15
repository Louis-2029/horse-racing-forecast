# load packages
library(fpp3)
library(dplyr)

######################################################################
# Don't change anything here

Grading <- FALSE

if (Grading==TRUE){
  load("data2015.RData")
  load("data2016.RData")
  load("data2017.RData")
  load("data2018.RData")
  load("data2019.RData")
  Train1 <- data2015
  Train2 <- data2016
  Train3 <- data2017
  Train4 <- data2018
  Test1 <- data2019
} else {
  load("data2014.RData")
  load("data2015.RData")
  load("data2016.RData")
  load("data2017.RData")
  load("data2018.RData")
  Train1 <- data2014
  Train2 <- data2015
  Train3 <- data2016
  Train4 <- data2017
  Test1 <- data2018
}
####################################################################
# Use Train1, Train2, Train3, Train4, Test1 instead of
# data2014,..., data2018 in your codes.
# Csum extraction
# Csum in training sets
Csum_train_1=Train1%>%
  mutate(Csum=WIN_POOL.y-WIN_POOL.x)%>% 
  pull(Csum)

Csum_train_2=Train2%>%
  mutate(Csum=WIN_POOL.y-WIN_POOL.x)%>% 
  pull(Csum)

Csum_train_3=Train3%>%
  mutate(Csum=WIN_POOL.y-WIN_POOL.x)%>% 
  pull(Csum)

Csum_train_4=Train4%>%
  mutate(Csum=WIN_POOL.y-WIN_POOL.x)%>% 
  pull(Csum)

# Csum in test sets
Csum_test=Test1%>%
  mutate(Csum=WIN_POOL.y-WIN_POOL.x)%>% 
  pull(Csum)


# training set and time series preparation
Train1_Csum=Train1 %>% 
  mutate(Csum=Csum_train_1)

Train1_Csum_avg=Train1 %>% 
  mutate(Csum=Csum_train_1) %>% 
  group_by(WIN_TIME.y) %>% 
  summarise(Csum=mean(Csum))

Train2_Csum=Train2 %>% 
  mutate(Csum=Csum_train_2)

Train2_Csum_avg=Train2 %>% 
  mutate(Csum=Csum_train_2) %>% 
  group_by(WIN_TIME.y) %>% 
  summarise(Csum=mean(Csum))

Train3_Csum=Train3 %>% 
  mutate(Csum=Csum_train_3)

Train3_Csum_avg=Train3 %>% 
  mutate(Csum=Csum_train_3) %>% 
  group_by(WIN_TIME.y) %>% 
  summarise(Csum=mean(Csum))

Train4_Csum=Train4 %>% 
  mutate(Csum=Csum_train_4)

Train4_Csum_avg=Train4 %>% 
  mutate(Csum=Csum_train_4) %>% 
  group_by(WIN_TIME.y) %>% 
  summarise(Csum=mean(Csum))

# training set and time series construction
Test_Csum=Test1 %>% 
  mutate(Csum=Csum_test)

Test_Csum_avg=Test1 %>% 
  mutate(Csum=Csum_test) %>% 
  group_by(WIN_TIME.y) %>% 
  summarise(Csum=mean(Csum))

# training and testing set and time series construction
Train_Csum=rbind(Train1_Csum,Train2_Csum,
                 Train3_Csum,Train4_Csum)

Train_Csum_avg=rbind(Train1_Csum_avg,Train2_Csum_avg,
                     Train3_Csum_avg,Train4_Csum_avg)

whole_Csum=rbind(Train_Csum,Test_Csum)

whole_Csum_avg=rbind(Train_Csum_avg,Test_Csum_avg)

n_train=dim(Train_Csum)[1]
n_test=dim(Test_Csum)[1]
n=dim(whole_Csum)[1]
n_train_avg=dim(Train_Csum_avg)[1]
n_test_avg=dim(Test_Csum_avg)[1]
n_avg=dim(whole_Csum_avg)[1]

Train_ts=Train_Csum %>% 
  mutate(num=1:n_train) %>% 
  as_tsibble(index = num)

Train_avg_ts=Train_Csum_avg %>% 
  mutate(num=1:n_train_avg) %>% 
  as_tsibble(index = num)

Test_ts=Test_Csum %>% 
  mutate(num=(n_train+1):(n_train+n_test)) %>% 
  as_tsibble(index = num)

Test_avg_ts=Test_Csum_avg %>% 
  mutate(num=(n_train_avg+1):(n_train_avg+n_test_avg)) %>% 
  as_tsibble(index = num)

whole_ts=whole_Csum %>% 
  mutate(num=1:n) %>% 
  as_tsibble(index = num)

whole_avg_ts=whole_Csum_avg %>% 
  mutate(num=1:n_avg) %>% 
  as_tsibble(index = num)

# visualization of training/testing data set and daily Csum mean
Train_avg_ts %>% 
  autoplot(Csum)+
  labs(title="daily mean of Csum in training set")

Test_avg_ts %>% 
  autoplot(Csum)+
  labs(title="daily mean of Csum in testing set")

whole_avg_ts %>% 
  autoplot(Csum)+
  labs(title="daily mean of Csum in the whole data set")

Train_ts %>% 
  autoplot(Csum)+
  labs(title="the training set")

Test_ts %>% 
  autoplot(Csum)+
  labs(title="the testing set")

whole_ts %>% 
  autoplot(Csum)+
  labs(title="the whole data set")

# MAPE and QS evaluation
# MAPE, given the true Csum and estimated Csum
compute_MAPE=function(y_hat,y){
  return(mean(100*abs(y_hat-y)/y))
}

# Quantile score
compute_QS=function(fp,y,p=0.95){
  fp=as.numeric(fp)
  y=as.numeric(y)
  n=length(y)
  output_vec=vector(length=n)
  for (j in 1:n){
    if (y[j]<fp[j]){
      output_vec[j]=2*(1-p)*(fp[j]-y[j])
    }
    else{
      output_vec[j]=2*p*(y[j]-fp[j])
    }
  }
  return(output_vec)
}

# use benchmark Mean method to view the result
## construct basic model
benchmark_fit=Train_avg_ts %>% 
  model(Mean=MEAN(Csum))

## use the model to do forecast
benchmark_fc=benchmark_fit %>% 
  forecast(h=n_test_avg)

## visualization
benchmark_fc %>% 
  autoplot(whole_avg_ts)

## performance in daily mean time series
#accuracy(benchmark_fc,whole_avg_ts)
#accuracy(benchmark_fc,Test_avg_ts,list(qs=quantile_score), probs=0.95)

## treat the forecast with daily mean as the point estimation for each race in that day
## prepare the original forecast
benchmark_fc_raw=data.frame(Csum=1:n_test,num=(n_train+1):(n_train+n_test))
## this is the unique days in the testing set
fc_dates=unique(Test_ts$WIN_TIME.y)
## this is the forecast value in the testing set
fc_vals=benchmark_fc$.mean

## combine them as a data frame
refer_tal=data.frame(fc_date=fc_dates,fc_val=fc_vals)
refer_tal

## restore the original forecast
## we need to test n_test
vec=vector(length = n_test)
for (i in 1:n_test){
  date=Test_ts$WIN_TIME.y[i]
  temp=refer_tal$fc_val
  val_fc=temp[which(refer_tal$fc_date==date)]
  vec[i]=val_fc
}

benchmark_fc_raw$Csum=vec
#benchmark_fc_raw

## visualization
## only need two variables
Test_Csum_vis=cbind(Test_ts$num,Test_Csum$Csum)
Test_Csum_vis=data.frame(Csum=Test_Csum_vis[,2],num=Test_Csum_vis[,1],
                         type=rep("True",n_test))

benchmark_fc_raw_vis=data.frame(F_Csum=benchmark_fc_raw$Csum,num=benchmark_fc_raw$num,
                                type=rep("Forecast",n_test))
#Test_Csum_vis
#benchmark_fc_raw_vis

combined_df_1=cbind(Test_Csum_vis,F_Csum=benchmark_fc_raw_vis$F_Csum)
#combined_df_1

ggplot(combined_df_1,aes(x=num))+
  geom_line(aes(y=Csum,color="True"))+
  geom_line(aes(y=F_Csum,color="Forecast"))+
  labs(title = "Mean method forecast result")

# performance in the whole time series
# MAPE computation
compute_MAPE(benchmark_fc_raw$Csum,Csum_test)

# quantile score
# do the same for quantile upper interval, recover the whole test set
benchmark_fc_raw_new=benchmark_fc_raw %>% 
  mutate(upper_95=1:n_test)

bench_fc_95CI_df=benchmark_fit %>% 
  forecast(h=n_test_avg) %>% 
  hilo(level=0.9)

bench_fc_95CI=bench_fc_95CI_df$`0.9%`
bench_fc_95CI_upper=bench_fc_95CI$upper
# this is the unique days in the testing set
fc_dates=unique(Test_ts$WIN_TIME.y)
# this is the upper forecast value in the testing set
fc_vals=bench_fc_95CI_upper

# combine them as a data frame
refer_tal=data.frame(fc_date=fc_dates,fc_val=fc_vals)
refer_tal


# restore the original forecast
# we need to test n_test
vec=vector(length = n_test)
for (i in 1:n_test){
  # find the date, refer to the value(upper 95)
  date=Test_ts$WIN_TIME.y[i]
  temp=refer_tal$fc_val
  val_fc=temp[which(refer_tal$fc_date==date)]
  vec[i]=val_fc
}
benchmark_fc_raw_new$upper_95=vec
benchmark_fc_raw_new

# compute the quantile score of benchmark
QS_vec_bench=compute_QS(benchmark_fc_raw_new$upper_95,Csum_test)
QS_bench=mean(QS_vec_bench)
QS_bench


# arima model
# find difference order d
# KPSS test
Train_avg_ts %>% 
  features(Csum,unitroot_kpss)

Train_ts %>% 
  features(Csum,unitroot_ndiffs)

# It indicates d=1
Train_avg_ts=Train_avg_ts %>% 
  mutate(diff_Csum=difference(Csum))
Train_avg_ts$WIN_TIME.y=NULL

# find autoregressive order p and moving average order q
# acf and pacf plot
Train_avg_ts %>% 
  ACF(diff_Csum) %>% 
  autoplot()+
  labs(title="acf plot of difference of Csum")

Train_avg_ts %>% 
  PACF(diff_Csum) %>% 
  autoplot()+
  labs(title="pacf plot of difference of Csum")

# find out that 1,1,2 is a good choice
arima_fit = Train_avg_ts %>% 
  model(arima210 = ARIMA(Csum ~ pdq(4,1,0)),
        arima013 = ARIMA(Csum ~ pdq(0,1,1)),
        stepwise = ARIMA(Csum),
        search = ARIMA(Csum, stepwise=TRUE))

# fit the model on Train set
arima_fit_112=Train_avg_ts %>% 
  model(ARIMA(Csum~pdq(1,1,2)))
#arima_fit_2

# get the fitted Csum on the training set
arima_train=arima_fit_112 %>% 
  augment() %>% 
  select(.fitted)

arima_train
# refit the model on Testing set
arima_test_refit=arima_fit_112 %>% 
  refit(Test_avg_ts)

arima_test=arima_test_refit %>% 
  augment() %>% 
  select(.fitted)

arima_test_fc=arima_test$.fitted

# prepare the original forecast
arima_fc_raw_2=data.frame(Csum=1:n_test,num=(n_train+1):(n_train+n_test))
fc_dates=unique(Test_ts$WIN_TIME.y)
fc_vals=arima_test_fc
refer_tal=data.frame(fc_date=fc_dates,fc_val=fc_vals)

# restore the original forecast
vec=vector(length = n_test)
for (i in 1:n_test){
  # each day will have several races
  date=Test_ts$WIN_TIME.y[i]
  # find the forecast value of the day
  temp=refer_tal$fc_val
  val_fc=temp[which(refer_tal$fc_date==date)]
  vec[i]=val_fc
}

arima_fc_raw_2$Csum=vec
#arima_fc_raw_2

# MAPE and QS of arima model
# it is better than forecasting them together
MAPE=compute_MAPE(arima_fc_raw_2$Csum,Csum_test)
MAPE

# QS
# get the upper 95 quantile
arima_df=arima_fit_112 %>% 
  forecast(new_data = Test_avg_ts) %>% 
  hilo(level=0.9)
arima_df
arima_upper_95=arima_df$`0.9%`$upper
arima_upper_95

# extend it to the whole testing set
# do the same for quantile upper interval, recover the whole test set
arima_fc_raw=data.frame(Csum=1:n_test,num=(n_train+1):(n_train+n_test))
arima_fc_raw_new=arima_fc_raw %>% 
  mutate(upper_95=1:n_test)

# this is the unique days in the testing set
fc_dates=unique(Test_ts$WIN_TIME.y)
# this is the upper forecast value in the testing set
fc_vals=arima_upper_95

# combine them as a data frame
refer_tal=data.frame(fc_date=fc_dates,fc_val=fc_vals)
refer_tal

# restore the original forecast
# we need to test n_test
vec=vector(length = n_test)
for (i in 1:n_test){
  # find the date, refer to the value(upper 95)
  date=Test_ts$WIN_TIME.y[i]
  temp=refer_tal$fc_val
  val_fc=temp[which(refer_tal$fc_date==date)]
  vec[i]=val_fc
}
arima_fc_raw_new$upper_95=vec
arima_fc_raw_new

# compute the quantile score of benchmark
QS_vec=compute_QS(arima_fc_raw_new$upper_95,Csum_test)
QS=mean(QS_vec)
QS


arima_fc_raw_112_vis=data.frame(F_Csum=arima_fc_raw_2$Csum,num=arima_fc_raw_2$num,
                              type=rep("Forecast",n_test))

combined_df_4=cbind(Test_Csum_vis,F_Csum=arima_fc_raw_112_vis$F_Csum)

# visualization
ggplot(combined_df_4,aes(x=num))+
  geom_line(aes(y=Csum,color="True"))+
  geom_line(aes(y=F_Csum,color="Forecast"))+
  labs(title = "Forecast result of ARIMA model")

