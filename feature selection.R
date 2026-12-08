
library(corrgram)
library(e1071)
#library(GPareto)
library(DiceKriging)
library(DiceOptim)
setwd("C:/Users/HP/Desktop/多目标")
source("特征计算.R")
data.raw = read.csv("delta.H-delta.T.csv")

#str(data.raw)
#data.raw = data.raw[, c("Ti", "Ni", "Hf", "delta.H", "delta.T")]
data.train = features(data.raw)#计算每种成分的特征
write.csv(data.train, "new_features.csv")

data.training = data.train[, c("shc", "VEC", "D", "r", "pe", "mp", "ei","ram",  "ef",  "re",  "af", "vdwr", "nma",  "vep", "ee", "ym", "sm", "pr", "ewf", "clte" ,"delta.H", "delta.T")]
data.training[, "delta.H"] = -data.training$delta.H
#colnames(data.training)[7] = "es"
data.training.tt = data.train[, c("Ti", "Ni", "Hf")]
str(data.training)

corrgram(data.training[, ], order = T, lower.panel = panel.shade, upper.panel = panel.pie)

correlation = cor(data.training[, ],  method = "pearson")
write.csv(correlation,"correlation.csv")
correlation[which(abs(correlation) >= 0.70)] = "T"


######前向筛选

##### load library #####
library(randomForest)
library(randomForestCI)
library(vcd)
library(corrgram)
library(leaps) # for subset selection
library(glmnet) # for lasso
library(gbm) # for grediant boosting
#library(matrixStats) # for rowSds
library(e1071) # the e1071 library contains implementations for a number of statistical learning methods.
library(boot) # for bootstrap

##### load functions #####
setwd("C:/Users/HP/Desktop/多目标")
#source("Features-ceramic-NEW-NCT.R")
#source("Features-ceramic.R")
source("functions.R")
source("forward-subset.R")

##### load data #####
rawdata = read.csv("features-delta.T.csv")
data.training.tem = na.omit(rawdata)

############## -----leave one out cross validation error calculation----- ###############
############################################################################################################################
##### for T0
data.training = cbind(data.training.tem[, 1:10], data.training.tem[, 11])
colnames(data.training)[11] = "es"
data.training$es

fn.backward.feature.cv(data.training, data.training, seed = 127, model = "rf", ntree = 5000)
fn.backward.feature.cv(data.training, data.training, seed = 127, model = "svr", ntree)
#fn.backward.feature.cv(data.training, data.training, seed = 127, model = "gboosting", ntree)
fn.backward.feature.cv(data.training, data.training, seed = 127, model = "krr", ntree)
fn.backward.feature.cv(data.training, data.training, seed = 127, model = "linear", ntree)

cv_error <- read.csv(paste0("cverror.", "svr", 1, ".csv"))
error_min = c(min(cv_error$cverror))
plot(rep(1,dim(cv_error)[1]), cv_error$cverror, xlim=c(0, 10),ylim=c(0, 1000),
     xlab = "Number of features", ylab = "cverror", main = "svr")
i <- 2
while(i <= 10){
  cv_error <- read.csv(paste0("cverror.", "svr", i, ".csv"))
  error_min = c(error_min, min(cv_error$cverror))
  points(rep(i,dim(cv_error)[1]), cv_error$cverror)
  i <- i+1
}
lines(c(1:10), error_min, pch=16, col='red')
points(c(1:10), error_min, pch=16, col='red')

