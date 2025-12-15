# install.packages("data.table")
# install.packages("fpp3")
# install.packages("dplyr")
# install.packages('xgboost')

library(xgboost)
library(dplyr)
require(data.table)
require(fpp3)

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

Train = rbind(Train1, Train2, Train3, Train4)
Test = Test1

# Calculate Csum
Test$Csum <- Test %>% mutate(Csum=WIN_POOL.y-WIN_POOL.x) %>% pull(Csum)
Train$Csum <- Train %>% mutate(Csum=WIN_POOL.y-WIN_POOL.x) %>% pull(Csum)

WIN_ODDS_COLUMNS = c('WIN_ODDS_1.x', 'WIN_ODDS_2.x', 'WIN_ODDS_3.x',
                 'WIN_ODDS_4.x', 'WIN_ODDS_5.x', 'WIN_ODDS_6.x', 'WIN_ODDS_7.x',
                 'WIN_ODDS_8.x', 'WIN_ODDS_9.x', 'WIN_ODDS_10.x', 'WIN_ODDS_11.x',
                 'WIN_ODDS_12.x', 'WIN_ODDS_13.x', 'WIN_ODDS_14.x')
WIN_MODEL_COLUMNS = c('WIN_MODEL_1.x',
                  'WIN_MODEL_2.x', 'WIN_MODEL_3.x', 'WIN_MODEL_4.x', 'WIN_MODEL_5.x',
                  'WIN_MODEL_6.x', 'WIN_MODEL_7.x', 'WIN_MODEL_8.x', 'WIN_MODEL_9.x',
                  'WIN_MODEL_10.x', 'WIN_MODEL_11.x', 'WIN_MODEL_12.x', 'WIN_MODEL_13.x',
                  'WIN_MODEL_14.x')
use_columns = c(c('ID', 'WIN_POOL.x', 'Csum'), WIN_ODDS_COLUMNS, WIN_MODEL_COLUMNS)

# Filter features
Train <- Train |>
  select(all_of(use_columns))
Test <- Test |>
  select(all_of(use_columns))

# Compute new features

compute_new_features <- function(X) {
  X = data.frame(X)
  X$n_horses = X |>
    select(all_of(WIN_ODDS_COLUMNS)) |>
    apply(2, function(x) x > 0) |>
    rowSums()
  
  X$min_win_odds = X |>
    select(all_of(WIN_ODDS_COLUMNS)) |>
    apply(1, min)
  X$max_win_odds = X |>
    select(all_of(WIN_ODDS_COLUMNS)) |>
    apply(1, max)
  X$win_odds_diff = X$max_win_odds - X$min_win_odds
  
  X$min_win_model = X |>
    select(all_of(WIN_MODEL_COLUMNS)) |>
    apply(1, min)
  X$max_win_model = X |>
    select(all_of(WIN_MODEL_COLUMNS)) |>
    apply(1, max)
  X$min_win_model = X$max_win_model - X$min_win_model
  
  X = X |>
    select(-WIN_MODEL_COLUMNS, -WIN_ODDS_COLUMNS)
  
  return(X)
}
Train = compute_new_features(Train)
Test = compute_new_features(Test)

# Convert the integer column to a date column
Train$date <- as.Date(as.character(Train$ID), format = "%Y%m%d")
Test$date <- as.Date(as.character(Test$ID), format = "%Y%m%d")

# Define utils to work with dates
dates = unique(c(Train$date, Test$date))
date_to_ind = function(date) {
  return(which(dates==date))
}
ind_to_date = function(ind) {
  return(dates[ind])
}

# Convert date to index
Train$date_ind <- sapply(Train$date, date_to_ind)
Test$date_ind <- sapply(Test$date, date_to_ind)

# Calculate average Csum by date
TrainCsumByDay <- Train %>%
  group_by(date_ind) %>%
  summarise(CsumByDay = mean(Csum)) %>%
  as_tsibble(index=date_ind)
TestCsumByDay <- Test %>%
  group_by(date_ind) %>%
  summarise(CsumByDay = mean(Csum)) %>%
  as_tsibble(index=date_ind)

# Fit ARIMA model
arima_fit <- TrainCsumByDay |>
    model(ARIMA(CsumByDay ~ pdq(4,1,1)))
arima_pred_train <- arima_fit |>
  augment() |> 
  select(.fitted) |>
  as_tibble() |> 
  rename("ARIMA_pred"=".fitted")

# Evaluate ARIMA model on Test set
arima_refit_test <- arima_fit |>
  refit(TestCsumByDay)
arima_pred_test <- arima_refit_test |>
  augment() |> 
  select(.fitted) |>
  as_tibble() |> 
  rename("ARIMA_pred"=".fitted")

# MAPE(test_csum_arima_pred$ARIMA_pred - TestCsumByDay$CsumByDay, TestCsumByDay$CsumByDay)
# MAPE(train_csum_arima_pred$ARIMA_pred - TrainCsumByDay$CsumByDay, TrainCsumByDay$CsumByDay)

# Add prediction to test dataframe
Test <- merge(Test, arima_pred_test, by = "date_ind", all.x = TRUE)
Train <- merge(Train, arima_pred_train, by = "date_ind", all.x = TRUE)

# Evaluate ARIMA model
print(paste("Train ARIMA MAPE =", MAPE(Train$ARIMA_pred - Train$Csum, Train$Csum)))
print(paste("Test  ARIMA MAPE =", MAPE(Test$ARIMA_pred - Test$Csum, Test$Csum)))

# Construct dataset for xgboost
set.seed(1)

train_indices <- sample(1:nrow(Train), 0.7 * nrow(Train))
Train_xgboost = Train[train_indices,]
Validation_xgboost = Train[-train_indices,]

xgboost_target_train = Train_xgboost |> mutate(target=Csum - ARIMA_pred) |> pull(target)
xgboost_target_val = Validation_xgboost |> mutate(target=Csum - ARIMA_pred) |> pull(target)
xgboost_target_test = Test |> mutate(target=Csum - ARIMA_pred) |> pull(target)

Train_xgboost <- Train_xgboost |>
  select(-Csum, -date, -ARIMA_pred, -ID, -date_ind)
Val_xgboost <- Validation_xgboost |>
  select(-Csum, -date, -ARIMA_pred, -ID, -date_ind)
Test_xgboost <- Test |>
  select(-Csum, -date, -ARIMA_pred, -ID, -date_ind)

dtrain <- xgb.DMatrix(data = as.matrix(Train_xgboost), label = xgboost_target_train)
dval <- xgb.DMatrix(data = as.matrix(Val_xgboost), label = xgboost_target_val)
dtest <- xgb.DMatrix(data = as.matrix(Test_xgboost), label = xgboost_target_test)

# Set hyperparameters
params <- list(
  objective = "reg:squarederror",
  eval.metric = "rmse"
)

# Fit model

set.seed(123)
xgboost_model <- xgb.train(
  params = params, data = dtrain,
  nrounds = 500,
  eta=0.01,
  max_depth=3,
  early_stopping_rounds = 100,
  watchlist = list(dtrain = dtrain, dval = dval)
)


# Evaluate xgboost + ARIMA
xgboost_pred_train <- predict(xgboost_model, dtrain)
xgboost_pred_val <- predict(xgboost_model, dval)
xgboost_pred_test <- predict(xgboost_model, dtest)

print(paste("Val  xgboost MAPE =", MAPE(Train$ARIMA_pred[-train_indices] + xgboost_pred_val - Train$Csum[-train_indices], Train$Csum[-train_indices])))
print(paste("Test xgboost MAPE =", MAPE(Test$ARIMA_pred + xgboost_pred_test - Test$Csum, Test$Csum)))

##################################
# Optional Visualization

Test$ind = 1:dim(Test)[1]
Test |> ggplot(aes(x = ind)) +
  geom_line(aes(y = ARIMA_pred + xgboost_pred_test, color = "ARIMA + xgboost"), linetype = 1) +
  geom_line(aes(y = ARIMA_pred, color = "ARIMA"), linetype = 1) +
  geom_line(aes(y = Csum, color = "Csum"), linetype = 2) +
  labs(title = "Prediction vs True value", x = "Race number", y = "C_sum") +
  theme_minimal() +
  scale_color_manual(values = c("blue", "red", "green"), name = "Legend Title")
