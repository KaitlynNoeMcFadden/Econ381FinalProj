# libraries
library(data.table)
library(pdp)
library(randomForest)
library(trainsplit)
library(MLmetrics)
library(randomForestExplainer) 
library(ggplot2)
library(plotly)
library(ggthemes)

# suppress sci notation
options(scipen=5)

# read in data
data = na.omit(fread('https://vincentarelbundock.github.io/Rdatasets/csv/stevedata/anes_partytherms.csv',
             stringsAsFactors = T))
# for scatter plots
data2 = na.omit(fread('https://vincentarelbundock.github.io/Rdatasets/csv/stevedata/anes_partytherms.csv',
                      stringsAsFactors = T))
# drop uneeded/correlated cells
data$rownames = NULL
data$uid = NULL
data$pid7 = NULL
data$therm_dem = NULL
data$therm_gop = NULL
data$therm_bmp = NULL
# codebook: https://vincentarelbundock.github.io/Rdatasets/doc/stevedata/anes_partytherms.html

# creating new variable
data[, socec_stat := round(((educat * incomeperc) * 2.85714285714), 0)]

# FOR PDPs
# treat it as category
data$race4 = as.factor(data$race4)

# TRAINSPLIT
# re run trainsplit when using as.factor
trainsplit(data, trainpct = 0.75, seed = 123)
# RUN MODEL
mod_rf = randomForest(mpti ~ ., data = data_train, importance = T, ntree = 100, seed = 123)
# plot(mod_rf)

# MAKE PREDICTIONS
data_train[, mpti_pred:= predict(mod_rf, newdata = data_train)]
data_test[, mpti_pred:= predict(mod_rf, newdata = data_test)]
# SCORES
MAPE(data_train$mpti_pred, data_train$mpti) # in sample
MAPE(data_test$mpti_pred, data_test$mpti) # out of sample 

# NON LINEAR PDP
partial(mod_rf, pred.var = 'age', plot = T) # non linear
# INTERACTION EFFECT
# if both continuous, would swap pos
# categ is the split
partial(mod_rf, pred.var = c('race4', 'age'), plot = T)

# IMPORTANCE OF VARIABLES
min_depth_table = min_depth_distribution(mod_rf) 
plot_min_depth_distribution(min_depth_table)
# IMPORTANCE OF VARIABLES
varImpPlot(mod_rf)

# scatterplots
data2[,raceCat:= ifelse(race4==1, 'White', ifelse(race4==2, "Black", 
                                                 ifelse(race4==3, "Hispanic", 
                                                        "Other")))]
ggplot(data2) + 
  geom_point(aes(x = therm_dem, y = mpti, color = raceCat)) +
  ggtitle('Thermometer Rating of Democratic Party') + 
  xlab('Dem. Party Rating') + ylab('MPTI') + theme_bw()

data2[, unemployedCat:= ifelse(unemployed == 1, "unemployed", "employed")]
ggplot(data2) + 
  geom_point(aes(x = therm_gop, y = mpti, color = unemployedCat))+
  ggtitle('Thermometer Rating of Republican Party') + 
  xlab('Rep. Party Rating') + ylab('MPTI') + theme_bw()

# panel data
myplot = ggplot(data2) + 
  geom_point(aes(x = year, y = mpti, color = stateabb))+ 
  ggtitle('mPTI by State') + 
  xlab('Year') + ylab('MPTI')
ggplotly(myplot)

myplot = ggplot(data) + 
  geom_point(aes(x = year, y = socec_stat, color = stateabb))+ 
  ggtitle('mPTI by State') + 
  xlab('Year') + ylab('MPTI')
ggplotly(myplot)

summary(data[, .(age, mpti, distrust_govt)])
# median age is 41, median mpti is 50, and median distrust in govt is a 3

             