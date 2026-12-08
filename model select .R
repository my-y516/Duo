#library(vcd)
library(corrgram)
library(leaps) # for subset selection
library(glmnet) # for lasso
library(gbm) # for grediant boosting
#library(matrixStats) # for rowSds
library(e1071) # the e1071 library contains implementations for a number of statistical learning methods.
library(boot) # for bootstrap
source("functions.R")
rawdata = read.csv("features-delta.T.csv")
#rawdata1 = rawdata[ ,c(11:102, 107)]
#data.training1 = na.omit(rawdata)

##################### training data
data.training = rawdata[, c("ei","vep","ef","es")]
#data.training[, "NCT"] = data.training$Ba*0 + data.training$Ca*0 + data.training$Sr*(-1) + data.training$Cd*0 + data.training$Ti*0 + data.training$Zr*(-1) + data.training$Sn*(-1) + data.training$Hf*(-1)
#data.training[, "AV"] = (data.training$Ba*37.94 + data.training$Ca*26.02 + data.training$Sr*33.19 + data.training$Cd*12.94)/(data.training$Ti*10.623 + data.training$Zr*13.99 + data.training$Sn*16.34 + data.training$Hf*13.4)
#data.training[, "tA.B"] = (data.training$Ba*1.61 + data.training$Ca*1.34 + data.training$Sr*1.44 + data.training$Cd*1.31)*(data.training$Ti*0.605 + data.training$Zr*0.72 + data.training$Sn*0.69 + data.training$Hf*0.71)
#data.training[, "ENP"] = (data.training$Ba*0.89 + data.training$Ca*1 + data.training$Sr*0.95 + data.training$Cd*1.69)/(data.training$Ti*1.54 + data.training$Zr*1.33 + data.training$Sn*1.96 + data.training$Hf*1.3)
#data.training[, "p"] = (data.training$Ba*39.7 + data.training$Ca*22.8 + data.training$Sr*27.6 + data.training$Cd*7.2)*(data.training$Ti*14.6 + data.training$Zr*17.9 + data.training$Sn*7.7 + data.training$Hf*16.2)
#data.training = data.training[, c("NCT", "AV", "tA.B", "ENP", "p", "es")]
#############################################################################################
######################################## models #############################################
set.seed(12)
regressor = "lasso.fit.6f"
x = model.matrix(es ~., data.training)[, -1]
y = data.training$es
lasso.fit.6f = glmnet(x, y, alpha = 1)

plot(fn.model.lasso.6f(data.training, data.training) ~ data.training$es, 
     ylab = "Predicted values", xlab = "Measured values",
     pch = 21, col = "darkblue", cex = 1.5, bg="darkblue",xlim= c(-50,0), ylim = c(-50,0))
abline(0, 1, lwd =2, col = "red")

######################################## SVR ##############################################
#######全部数据作为训练集    
set.seed(100)
regressor  = "SVR.rbf"
#data.training = rbind(data.training, iteration1)
#data.training = na.omit(data.training)
svr.model.train = fn.model.svr.rbf(data.training, data.training)
#svr.model.test = fn.model.svr.rbf(data.training, data.training)
SVR.rbf.11= cbind(svr.model.train, data.training$es)
#svr.model.train = data.frame(svr.model.train)
write.csv(SVR.rbf.11, "svr.rbf.11.csv")

plot(svr.model.train ~ data.training$es,     #### plot curves after regress by fn.model.svr.rbf
     ylab = "Predicted values", xlab = "Measured values",
     pch = 21, col = "darkblue", cex = 1.5, bg="darkblue",xlim= c(-30,0), ylim = c(-30,0),main = paste0("SVR.rbf"))
abline(0, 1, lwd =2, col = "red")

seed = 10
set.seed(seed)
regressor  = "SVR.lin"

plot(fn.model.svr.lin(data.training, data.training) ~ data.training$es, 
     ylab = "Predicted values", xlab = "Measured values",
     pch = 21, col = "darkblue", cex = 1.5, bg="darkblue",xlim= c(-30,0), ylim = c(-30,0),main = paste0("SVR.lin"))
abline(0, 1, lwd =2, col = "red")


###### 8,2划分1次
set.seed(2378)
train <- sample(nrow(data.training),0.8*nrow(data.training))
data.train <- data.training[train,]
data.test <- data.training[-train,]
svr.model.train.1 = fn.model.svr.rbf(data.train, data.train)
svr.model.test.1 = fn.model.svr.rbf(data.train, data.test)
SVR.rbf.1= cbind(svr.model.train.1, data.train$es)
SVR.rbf.2= cbind(svr.model.test.1, data.test$es)
svr.model.train.1 = data.frame(svr.model.train.1)
svr.model.test.1 = data.frame(svr.model.test.1)
#write.csv(SVR.rbf.1, "svr.rbf.1.csv")
#write.csv(SVR.rbf.2, "svr.rbf.2.csv")
#plot(svr.model.train.1$svr.model.train.1~ data.train$es, xlab = "Measured Values", ylab = "Predicted Values",
     #pch = 1, col = "purple", cex = 1.5, bg="darkblue", xlim = c(-35, 5), ylim = c(-35, 5), main = "svr.rbf.train.es")
     #abline(0, 1, lwd =2, col = "red")
plot(svr.model.test.1$svr.model.test.1~ data.test$es, xlab = "Measured Values", ylab = "Predicted Values",
     pch = 1, col = "purple", cex = 1.5, bg="darkblue", xlim = c(-35, 5), ylim = c(-35, 5), main = "svr.rbf.test.es")
     abline(0, 1, lwd =2, col = "red")

R_R.svr.train <- 1-sum((data.train$es-svr.model.train.1$svr.model.train.1)^2)/sum((data.train$es-mean(data.train$es))^2)
R_R.svr.test <- 1-sum((data.test$es-svr.model.test.1$svr.model.test.1)^2)/sum((data.test$es-mean(data.test$es))^2)
rmse.svr.train <- sqrt((sum((data.train$es-svr.model.train.1$svr.model.train.1)^2))/dim(data.train)[1])
rmse.svr.test <- sqrt((sum((data.test$es-svr.model.test.1$svr.model.test.1)^2))/dim(data.test)[1])

     
######8：2划分50次
for(j in 1:2){
  set.seed(j)
  train <- sample(nrow(data.training),0.8*nrow(data.training))
  data.train <- data.training[train,]
  data.test <- data.training[-train,]
  svr.model.train.2 = fn.model.svr.rbf(data.train, data.train)
  svr.model.test.2= fn.model.svr.rbf(data.train, data.test)
  SVR.rbf.3= cbind(svr.model.train.2, data.train$es)
  SVR.rbf.4= cbind(svr.model.test.2, data.test$es)
  svr.model.train.2 = data.frame(svr.model.train.2)
  svr.model.test.2 = data.frame(svr.model.test.2)
  write.csv(SVR.rbf.3, "svr.rbf.3.csv")
  write.csv(SVR.rbf.4, "svr.rbf.4.csv")
  plot(svr.model.train.2$svr.model.train.2~ data.train$es, xlab = "Measured Values", ylab = "Predicted Values",
       pch = 1, col = "purple", cex = 1.5, bg="darkblue", xlim = c(0, 80), ylim = c(0, 80), main = "svr.rbf.train.es")
  abline(0, 1, lwd =2, col = "red")
  plot(svr.model.test.2$svr.model.test.2~ data.test$es, xlab = "Measured Values", ylab = "Predicted Values",
       pch = 1, col = "purple", cex = 1.5, bg="darkblue", xlim = c(0, 80), ylim = c(0,80), main = "svr.rbf.test.es")
  abline(0, 1, lwd =2, col = "red")
  R_R.svr.test <- 1-sum((data.test$es-svr.model.test.2$svr.model.test.2)^2)/sum((data.test$es-mean(data.test$es))^2)
  rmse.svr.test <- sqrt((sum((data.test$es-svr.model.test.2$svr.model.test.2)^2))/dim(data.test)[1])
  }







######## plot predicted points in former graph ###############
#datapredict = read.csv("predict best.csv")
#points(datapredict$predict ~ datapredict$measured, pch = 21, col = "red", cex = 1.5,  bg="red")
#points(datapredict$predict ~ datapredict$measured1, pch = 21, col = "green", cex = 1.5,  bg="green")

set.seed(10)
model.SVR.rbf.6f = fn.boot.prop.mean.error(data.training, data.training, "SVR.rbf", 12, 100, property)
fn.plot.model(model.SVR.rbf.6f$mean, model.SVR.rbf.6f$sd, data.training$es)

SVR.rbf= cbind(model.SVR.rbf.6f, data.training$es)
colnames(SVR.rbf) = c("mean", "sd", "es")
write.csv(SVR.rbf, "svr.rbf.csv")


##################### virtual data
data.virtual = read.csv("virtual_data.csv")
colnames(data.virtual) = c("Ba", "Ca", "Sr", "Cd", "Ti", "Zr", "Sn", "Hf")
data.virtual = data.virtual*100
data.virtual[, "NCT"] = data.virtual$Ba*0 + data.virtual$Ca*0 + data.virtual$Sr*(-1) + data.virtual$Cd*0 + data.virtual$Ti*0 + data.virtual$Zr*(-1) + data.virtual$Sn*(-1) + data.virtual$Hf*(-1)
data.virtual[, "AV"] = (data.virtual$Ba*37.94 + data.virtual$Ca*26.02 + data.virtual$Sr*33.19 + data.virtual$Cd*12.94)/(data.virtual$Ti*10.623 + data.virtual$Zr*13.99 + data.virtual$Sn*16.34 + data.virtual$Hf*13.4)
data.virtual[, "tA.B"] = (data.virtual$Ba*1.61 + data.virtual$Ca*1.34 + data.virtual$Sr*1.44 + data.virtual$Cd*1.31)*(data.virtual$Ti*0.605 + data.virtual$Zr*0.72 + data.virtual$Sn*0.69 + data.virtual$Hf*0.71)
data.virtual[, "ENP"] = (data.virtual$Ba*0.89 + data.virtual$Ca*1 + data.virtual$Sr*0.95 + data.virtual$Cd*1.69)/(data.virtual$Ti*1.54 + data.virtual$Zr*1.33 + data.virtual$Sn*1.96 + data.virtual$Hf*1.3)
data.virtual[, "p"] = (data.virtual$Ba*39.7 + data.virtual$Ca*22.8 + data.virtual$Sr*27.6 + data.virtual$Cd*7.2)*(data.virtual$Ti*14.6 + data.virtual$Zr*17.9 + data.virtual$Sn*7.7 + data.virtual$Hf*16.2)
data.virtual.u = data.virtual[, c("NCT", "AV", "tA.B", "ENP", "p")]

set.seed(10)
model.SVR.rbf.6f = fn.boot.prop.mean.error(data.training, data.virtual.u, "SVR.rbf", 12, 100, property)

data.virtual = cbind(data.virtual, model.SVR.rbf.6f)
colnames(data.virtual)[14:15] = c("prediction", "sd")
write.csv(data.virtual, "data.virtual.csv")


