# --- read data --- #
#library(vcd)
library(corrgram)
library(leaps) # for subset selection
library(glmnet) # for lasso
library(randomForest)
library(gbm) # for grediant boosting
#library(matrixStats) # for rowSds
library(e1071) # the e1071 library contains implementations for a number of statistical learning methods.
library(boot) # for bootstrap
library(tree)
source("functions.R")
setwd("C:/Users/HP/Desktop/多目标") 
rawdata = read.csv("features-delta.T.csv")#成分+特征+性能
#Tdata = rawdata[, c(2:9, 23, 25, 45)]    
#write.csv(Tdata, "Tdata.csv")
data.training=rawdata[,c("ei","vep","ef","es")]
write.csv(data.training, file = "data.training.csv")
####################relation between ea and es ##########################
rawdata1 = rawdata[,c(26, 12)]#选择的两个特征之一+es的列数
#write.csv(rawdata1, "rawdata1.csv")
data.training1 = na.omit(rawdata1)
write.csv(data.training1, "data.training1.csv")

data.training1 = read.csv("data.training1.csv")
data.training1 = data.training1[, c("ea", "delta.H")]
plot(data.training1$delta.H, data.training1$ea, xlab = "delta.H", ylab = "ea", pch = 21, col = "red", cex = 1.5, bg="red")

################# relation between ewf and es ############################
rawdata2 = rawdata[, c(45, 12)]  #选择的两个特征之一+es的列数
data.training2 = na.omit(rawdata2)
write.csv(data.training2, "data.training2.csv")

data.training2 = read.csv("data.training2.csv")
data.training2 = data.training2[, c("ewf", "delta.H")]
plot(data.training2$delta.H, data.training2$ewf, xlab = "delta.H", ylab = "ewf", pch = 21, col = "red", cex = 1.5, bg='red')

################relation between sm and es#################
rawdata3 = rawdata[, c(42, 12)]  #选择的两个特征之一+es的列数
data.training3 = na.omit(rawdata3)
write.csv(data.training3, "data.training3.csv")

data.training3 = read.csv("data.training3.csv")
data.training3 = data.training3[, c("sm", "delta.H")]
plot(data.training3$delta.H, data.training3$sm, xlab = "delta.H", ylab = "sm", pch = 21, col = "red", cex = 1.5, bg='red')

################relation between bm and es#################
rawdata4 = rawdata[, c(37, 12)]  #选择的两个特征之一+es的列数
data.training4 = na.omit(rawdata4)
write.csv(data.training4, "data.training4.csv")

data.training4 = read.csv("data.training4.csv")
data.training4 = data.training4[, c("bm", "delta.H")]
plot(data.training4$delta.H, data.training4$sm, xlab = "delta.H", ylab = "bm", pch = 21, col = "red", cex = 1.5, bg='red')

#################### a method to delete "NA","no" and "" in data ##############################  
#rawdata3 = rawdata[, c(23, 25, 45)]#两个特征+es
#data.training4 = data.training3[!data.training3$tto == "no", ]    ### delete "no"
#data.training5 = data.training4[!data.training4$tto == "", ]  ### delete "kongge"
#data.training = data.training5
#write.csv(data.training, file = "data.training.csv")
#data.training = read.csv("data.training.csv")


###########################################################################################################################

#colnames(data.training1)[1:11] = c("rA", "rB", "RAB", "t", "AENeV", "BENeV", "EN","AENP", "BENP", "ENP", "es")
#attach(data.training)
#corrgram(data.training1[,c(1:15)], order = FALSE, lower.panel = panel.shade, upper.panel = panel.pie)

# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
# # # # # # # # # # # # # # # BEST SUBSET SELECTION # # # # # # # # # # # # # # # # # # # #
#regit.features = regsubsets(es ~ ., 
#                            data = data.training, nvmax = 16)
#reg.summary = summary(regit.features)
#reg.summary
#names(reg.summary)
#reg.summary$rsq
#reg.summary$adjr2
#par(mfrow = c(2,2))
#plot(reg.summary$rss, xlab = "Number of Variables", ylab = "RSS", type = "b",col = "red", cex =2, pch =20)
#plot(reg.summary$adjr2, xlab = "Number of Variables", ylab = "Adjusted RSq", type = "b")
#which.max(reg.summary$adjr2)
#points(2, reg.summary$adjr2[2], col = "blue", cex = 2, pch = 20)
#which.min(reg.summary$adjr2)
#plot(regit.features, scale = "adjr2")

# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
# # # # # # # # # # # # # # # # # # # # #  LASSO  # # # # # # # # # # # # # # # # # # # # #
#x = model.matrix(es ~., data.training)[, -1]
#y = es
#grid = 10^seq(10, -2, length = 1000)
#lasso.es = glmnet(x, y, alpha = 1)
#lasso.es
#plot(lasso.es)


#dim(coef(lasso.es))
#set.seed(10)
#cv.out = cv.glmnet(x, y, alpha = 1)
#plot(cv.out)
#bestlam = cv.out$lambda.min
#out = glmnet(x, y, alpha =1)
#lasso.coef = predict(out, type = "coefficients", s = bestlam)
#lasso.coef
#lasso.coef[lasso.coef != 0]

# # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # # #
# # # # # # # # # # # # # # # # # Grediant Boosting # # # # # # # # # # # # # # # # # # # #
set.seed(100)
boost.es = gbm(es ~ ., 
              data = data.training, distribution = "gaussian", n.trees = 5000, interaction.depth = 7)
summary(boost.es)
a = data.frame(summary(boost.es))

data.training = data.training1[,c("EN", "ENP", "t", "es")]
corrgram(data.training[,], order = FALSE, lower.panel = panel.shade, upper.panel = panel.pie)

#boost.es1 = gbm(es ~ ., 
#                data = data.training, distribution = "gaussian", n.trees = 5000, interaction.depth = 7)
#summary(boost.es1)
#a = data.frame(summary(boost.es))

#############################################################################################
######################################## models #############################################

par(mfrow = c(2, 3))

##################################### linear Model ##########################################

lm.fit.6f = glm (es ~. , data = data.training)   ### linear fit
fn.plot.prevsmea(lm.fit.6f, data.training)     ### plot curves after linear fit

model.lm.fit.6f = fn.boot.prop.mean.error(data.training, data.training, "lm.fit.6f", 37, 1000, "es")   ### use function to boostrap
fn.plot.model(model.lm.fit.6f$mean, model.lm.fit.6f$sd, data.training$es)   

reg.summary.lin = summary(lm(predict(lm.fit.6f, data.training)~data.training$es))
#names(reg.summary)
#reg.summary$adj.r.squaredRsquared = cbind("lm.fit.6f", reg.summary$adj.r.squared)    ### write out ajusted r-squared
Rsquared = cbind("lm.fit.6f", reg.summary.lin$adj.r.squared)

cv.error.models = cbind("lm.fit.6f",cv.glm(data.training, lm.fit.6f)$delta[1])    ### write out cross-validation error

################################## polynomial Model #########################################

cv.error.6f = matrix( , nrow = 100, ncol = 5)   ### assign enough space for the following cycle
colnames(cv.error.6f) = c("i", "j", "k","l","cv-error")
a=1
for(i in 1:4){
  for(j in 1:4){
    glm.fit = glm(es ~ poly(ea,i) + poly(ewf,j)+ poly(sm,k)+ poly(bm,l), data = data.training)
    cv.error.6f[a,"cv-error"] = cv.glm(data.training, glm.fit)$delta[1]
    cv.error.6f[a,"i"] = i
    cv.error.6f[a,"j"] = j
    cv.error.6f[a,"k"] = k
    cv.error.6f[a,"l"] = l
    a = a + 3
    }
  }

cv.error.6f = na.omit(cv.error.6f)
barplot(cv.error.6f[,3])
plot(cv.error.6f[,3], ylab = "cv.error", xlab = "polynomial order", cex = 2, col = "darkblue", type ="b", pch = 16, xlim = c(0, 30), ylim = c(0.00075, 0.002) )
points(which(cv.error.6f[,3] == min(cv.error.6f[,3])), min(cv.error.6f[,3]), cex = 3, pch = 20, col = "red", xlim = c(100, 150))

cv.error.6f[3,]
which.min(cv.error.6f[, 3])

poly.fit.123121 = glm(es ~ poly(tct,2) + poly(tto,1), data = data.training) ### polynomial fit
fn.plot.prevsmea(poly.fit.123121, data.training)

model.poly.fit.123121 = fn.boot.prop.mean.error(data.training, data.training, "poly.fit.123121", 37, 1000, "es")  ### use function to boostrap
fn.plot.model(model.poly.fit.123121$mean, model.poly.fit.123121$sd, data.training$es)  ### plot curves after boostrap

reg.summary.poly = summary(lm(predict(poly.fit.123121, data.training)~data.training$es))
Rsquared = rbind(Rsquared, c("poly.fit.123121", reg.summary.poly$adj.r.squared))

#fn.cverror.gboost(data.training, 23, "poly123121")
cv.error.models = rbind(cv.error.models, c("poly.fit.123121", cv.error.6f[3,3]))


######################################## SVR ##############################################
seed = 100     
set.seed(seed)
regressor  = "SVR.rbf"
#data.training = rbind(data.training, iteration1)
#data.training = na.omit(data.training)

plot(fn.model.svr.rbf(data.training, data.training) ~ data.training$es,     #### plot curves after regress by fn.model.svr.rbf
     ylab = "Predicted values", xlab = "Measured values",
     pch = 21, col = "darkblue", cex = 1.5, bg="darkblue",xlim= c(-30,0), ylim = c(-30,0))
abline(0, 1, lwd =2, col = "red")

set.seed(seed)
model.SVR.rbf.6f = fn.boot.prop.mean.error(data.training, data.training, "SVR.rbf", 12, 10, es)
write.csv(model.SVR.rbf.6f,"svr.mean.sd.csv")
fn.plot.model(model.SVR.rbf.6f$mean, model.SVR.rbf.6f$sd, data.training$es)

set.seed(seed)
reg.summary.svr.rbf = summary(lm(fn.model.svr.rbf(data.training, data.training)~data.training$es))
Rsquared = rbind(Rsquared, c("svr.rbf.6f", reg.summary.svr.rbf$adj.r.squared))

set.seed(seed)
fn.cv.svr.rbf(data.training) ### select best(minimal) cv.error
cv.error.models = rbind(cv.error.models, c("svr.rbf.6f",   0.000959764))

##################################
seed = 10
set.seed(seed)
regressor  = "SVR.lin"

plot(fn.model.svr.lin(data.training, data.training) ~ data.training$es, 
     ylab = "Predicted values", xlab = "Measured values",
     pch = 21, col = "darkblue", cex = 1.5, bg="darkblue",xlim= c(0,0.3), ylim = c(0,0.3))
abline(0, 1, lwd =2, col = "red")

set.seed(seed)
model.SVR.lin.6f = fn.boot.prop.mean.error(data.training, data.training, "SVR.lin", 12, 10, property)
fn.plot.model(model.SVR.lin.6f$mean, model.SVR.rbf.6f$sd, data.training$es)

set.seed(seed)
reg.summary.svr.lin = summary(lm(fn.model.svr.lin(data.training, data.training)~data.training$es))
Rsquared = rbind(Rsquared, c("svr.lin.6f", reg.summary.svr.lin$adj.r.squared))

set.seed(seed)
fn.cv.svr.lin(data.training)  
cv.error.models = rbind(cv.error.models, c("svr.lin.6f",  0.001152086))

##################################
seed = 98
set.seed(seed)
regressor  = "SVR.poly"

plot(fn.model.svr.poly(data.training, data.training) ~ data.training$es,
     ylab = "Predicted values", xlab = "Measured values",
     pch = 21, col = "darkblue", cex = 1.5, bg="darkblue",xlim= c(-30,0), ylim = c(-30,0))
abline(0, 1, lwd =2, col = "red")


#set.seed(seed)
#model.SVR.poly.6f = fn.boot.prop.mean.error(data.training, data.training, "SVR.poly", 12, 1000, property)
#fn.plot.model(model.SVR.poly.6f$mean, model.SVR.poly.6f$sd, data.training$es)

#set.seed(seed)
#reg.summary.svr.poly = summary(lm(fn.model.svr.poly(data.training, data.training)~data.training$es))
#Rsquared = rbind(Rsquared, c("svr.poly.6f", reg.summary.svr.poly$adj.r.squared))

#set.seed(seed)
#fn.cv.svr.poly(data.training)
#cv.error.models = rbind(cv.error.models, c("svr.poly.6f", 0.001589713 ))

######################################## LASSO ##############################################
set.seed(12)
regressor = "lasso.fit.6f"
x = model.matrix(es ~., data.training)[, -1]
y = data.training$es
lasso.fit.6f = glmnet(x, y, alpha = 1)

plot(fn.model.lasso.6f(data.training, data.training) ~ data.training$es, 
     ylab = "Predicted values", xlab = "Measured values",
     pch = 21, col = "darkblue", cex = 1.5, bg="darkblue",xlim= c(0,80), ylim = c(0,80),main = paste0("lasso"))
abline(0, 1, lwd =2, col = "red")

set.seed(12)
model.lasso.fit.6f = fn.boot.prop.mean.error(data.training, data.training, "lasso.fit.6f", 37, 10, "es")
write.csv(model.lasso.fit.6f,"lasso.mean.sd.csv")
fn.plot.model(model.lasso.fit.6f$mean, model.lasso.fit.6f$sd, data.training$es)

set.seed(12)
reg.summary.lasso = summary(lm(fn.model.lasso.6f(data.training, data.training)~data.training$es))
Rsquared = rbind(Rsquared, c("lasso.fit", reg.summary.lasso$adj.r.squared))

set.seed(12)
cv.out = cv.glmnet(x, y, alpha = 1)
which.min(cv.out$cvm)
min(cv.out$cvm)
cv.error.models = rbind(cv.error.models, c("lasso.fit.6f",  0.00114203))

########8:2划分

  set.seed(80)
train <- sample(nrow(data.training),0.8*nrow(data.training))
data.train <- data.training[train,]
data.test <- data.training[-train,]
lasso.model.train.1 = fn.model.lasso.6f(data.train, data.train)
lasso.model.test.1 = fn.model.lasso.6f(data.train, data.test)
lasso.6f.1= cbind(lasso.model.train.1, data.train$es)
lasso.6f.2= cbind(lasso.model.test.1, data.test$es)
lasso.model.train.1 = data.frame(lasso.model.train.1)
lasso.model.test.1 = data.frame(lasso.model.test.1)
write.csv(lasso.6f.1, "lasso.6f.1.csv")
write.csv(lasso.6f.2, "lasso.6f.2.csv")
plot(lasso.model.train.1$lasso.model.train.1~ data.train$es, xlab = "Measured Values", ylab = "Predicted Values",
     pch = 1, col = "purple", cex = 1.5, bg="darkblue", xlim = c(0, 80), ylim = c(0,80), main = "lasso.train.es")
abline(0, 1, lwd =2, col = "red")
plot(lasso.model.test.1$lasso.model.test.1~ data.test$es, xlab = "Measured Values", ylab = "Predicted Values",
     pch = 1, col = "purple", cex = 1.5, bg="darkblue", xlim = c(0,80), ylim = c(0,80), main = "lasso.test.es")
abline(0, 1, lwd =2, col = "red")


R_R.lasso.train <- 1-sum((data.train$es-lasso.model.train.1$lasso.model.train.1)^2)/sum((data.train$es-mean(data.train$es))^2)
R_R.lasso.test <- 1-sum((data.test$es-lasso.model.test.1$lasso.model.test.1)^2)/sum((data.test$es-mean(data.test$es))^2)
rmse.svr.train <- sqrt((sum((data.train$es-lasso.model.train.1$s1)^2))/dim(data.train)[1])
rmse.svr.test <- sqrt((sum((data.test$es-lasso.model.test.1$s1)^2))/dim(data.test)[1])
}
######################################## GREDIANT BOOSTING ################################

set.seed(100)
Gboosting.fit.6f = gbm(es ~ ., 
               data = data.training, distribution = "gaussian", n.trees = 1000, interaction.depth = 4)

plot(fn.model.Gboosting.6f(data.training, data.training) ~ data.training$es, 
     ylab = "Predicted values", xlab = "Measured values",
     pch = 21, col = "darkblue", cex = 1.5, bg="darkblue",xlim= c(-60,0), ylim = c(-60,0),main="grediant boosting")
abline(0, 1, lwd =2, col = "red")

set.seed(100)
model.Gboosting.fit.6f = fn.boot.prop.mean.error(data.training, data.training, "Gboosting.fit.6f", 12, 10, property)
write.csv(model.Gboosting.fit.6f,"Gboosting.mean.sd.csv")
fn.plot.model(model.Gboosting.fit.6f$mean, model.Gboosting.fit.6f$sd, data.training$es)

set.seed(100)
reg.summary.Gboosting = summary(lm(fn.model.Gboosting.6f(data.training, data.training)~data.training$es))
#Rsquared = Rsquared[-7,]
Rsquared = rbind(Rsquared, c("Gboosting.fit", reg.summary.Gboosting$adj.r.squared))
        
set.seed(100)  
gboost = fn.cverror.gboost(data.training, 23, "Gboosting")  ###### call function LOOCV
cv.error.models = rbind(cv.error.models, c("gboost", gboost))


###### 8,2划分1次
set.seed(1654)
train <- sample(nrow(data.training),0.8*nrow(data.training))
data.train <- data.training[train,]
data.test <- data.training[-train,]
gboost.model.train.1 = fn.model.Gboosting.6f(data.train, data.train)
gboost.model.test.1 = fn.model.Gboosting.6f(data.train, data.test)
gboost.1= cbind(gboost.model.train.1, data.train$es)
gboost.2= cbind(gboost.model.test.1, data.test$es)
gboost.model.train.1 = data.frame(gboost.model.train.1)
gboost.model.test.1 = data.frame(gboost.model.test.1)
write.csv(gboost.1, "gboost.1.csv")
write.csv(gboost.2, "gboost.2.csv")
 plot(gboost.model.train.1$gboost.model.train.1~ data.train$es, xlab = "Measured Values", ylab = "Predicted Values",
     pch = 1, col = "purple", cex = 1.5, bg="darkblue", xlim = c(-30, 0), ylim = c(-30, 0), main = "gboost.train.es")
abline(0, 1, lwd =2, col = "red")
plot(gboost.model.test.1$gboost.model.test.1~ data.test$es, xlab = "Measured Values", ylab = "Predicted Values",
     pch = 1, col = "purple", cex = 1.5, bg="darkblue", xlim = c(-30, 0), ylim = c(-30, 0), main = "gboost.test.es")
abline(0, 1, lwd =2, col = "red")

R_R.gboost.train <- 1-sum((data.train$es-gboost.model.train.1$gboost.model.train.1)^2)/sum((data.train$es-mean(data.train$es))^2)
R_R.gboost.test <- 1-sum((data.test$es-gboost.model.test.1$gboost.model.test.1)^2)/sum((data.test$es-mean(data.test$es))^2)
rmse.svr.train <- sqrt((sum((data.train$es-svr.model.train.1$svr.model.train.1)^2))/dim(data.train)[1])
rmse.svr.test <- sqrt((sum((data.test$es-svr.model.test.1$svr.model.test.1)^2))/dim(data.test)[1])


###########################randomForest#################
seed = 10     
set.seed(seed)
regressor  = "randomForest"
#data.training = rbind(data.training, iteration1)
#data.training = na.omit(data.training)

plot(fn.model.rf(data.training, data.training,5000,4) ~ data.training$es,     #### plot curves after regress by fn.model.svr.rbf
     ylab = "Predicted values", xlab = "Measured values",
     pch = 21, col = "darkblue", cex = 1.5, bg="darkblue",xlim= c(-30,0), ylim = c(-30,0))
abline(0, 1, lwd =2, col = "red")


set.seed(100)
model.rf.fit.6f = fn.boot.prop.mean.error(data.training, data.training, "rf.fit.6f", 12, 10, property)
write.csv(model.rf.fit.6f,"rf.mean.sd.csv")
fn.plot.model(model.rf.fit.6f$mean, model.rf.fit.6f$sd, data.training$es)

for(j in 1:20){
  set.seed(j)
train <- sample(nrow(data.training),0.8*nrow(data.training))
data.train <- data.training[train,]
data.test <- data.training[-train,]
rf.model.train.1 = fn.model.rf(data.train, data.train,5000,4)
rf.model.test.1 = fn.model.rf(data.train, data.test,5000,4)
rf.1= cbind(rf.model.train.1, data.train$es)
rf.2= cbind(rf.model.test.1, data.test$es)
rf.model.train.1 = data.frame(rf.model.train.1)
rf.model.test.1 = data.frame(rf.model.test.1)
write.csv(rf.1, "rf.1.csv")
write.csv(rf.2, "rf.2.csv")
plot(rf.model.train.1$rf.model.train.1~ data.train$es, xlab = "Measured Values", ylab = "Predicted Values",
     pch = 1, col = "purple", cex = 1.5, bg="darkblue", xlim = c(0, 80), ylim = c(0, 80), main = "rf.train.es")
abline(0, 1, lwd =2, col = "red")
plot(rf.model.test.1$rf.model.test.1~ data.test$es, xlab = "Measured Values", ylab = "Predicted Values",
     pch = 1, col = "purple", cex = 1.5, bg="darkblue", xlim = c(0, 80), ylim = c(0, 80), main = "rf.test.es")#abline(0, 1, lwd =2, col = "red")
abline(0, 1, lwd =2, col = "red")
R_R.rf.train <- 1-sum((data.train$es-rf.model.train.1$rf.model.train.1)^2)/sum((data.train$es-mean(data.train$es))^2)
R_R.rf.test <- 1-sum((data.test$es-rf.model.test.1$rf.model.test.1)^2)/sum((data.test$es-mean(data.test$es))^2)
rmse.svr.train <- sqrt((sum((data.train$es-rf.model.train.1$rf.model.train.1)^2))/dim(data.train)[1])
rmse.svr.test <- sqrt((sum((data.test$es-rf.model.test.1$rf.model.test.1)^2))/dim(data.test)[1])
}
################################################ write csv #################################################

colnames(Rsquared) = c("models", "Rsquared")
write.csv(Rsquared, file = "Rsquared.csv")


colnames(cv.error.models) = c("models", "cv.error")
write.csv(cv.error.models, file = "cv.error.models.csv")
cv.error.models = read.csv("cv.error.models.csv")

############################################### plot cv.error with barplot function ##############################################
par(mfrow = c(1, 1))
cv.error.models$models = c("Lin", "Poly", "SVR.rbf", "SVR.lin", "Lasso", "Gboosting")
barplot(cv.error.models$cv.error, names.arg = cv.error.models$models, col = "blue", ylim = c(0, 0.0018))
box()
#points(cv.error.models$cv.error, col = "red", bg = "red")



##################################################################################################
##################################################################################################
######################### add predicted data(usually 4) to original data #########################

iteration1 = rbind(iteration1.rbf[1:2, 10:16], iteration1.poly[1, 10:16], iteration1.Gboosting[1, 10:16])    ##### find predicted data
#data.training = rbind(data.training, iteration1)      #### add predicted data to data.training
#data.training = na.omit(data.training)      
iteration1[,"pred"] = fn.model.svr.rbf(data.training, iteration1)     #### use data in data.training to predict data in iteration1
row.names(iteration1) = c("iter1.1", "iter1.2", "iter1.3", "iter1.4")
iteration1[1,"es"] = 0.1034     #### assign measured es to the dataframe
iteration1[2,"es"] = 0.3801
iteration1[3,"es"] = 0.2901
iteration1[4,"es"] = 0.0551

iteration1[,c("pred.mean", "pred.error")] = fn.boot.prop.mean.error(data.training, iteration1, "SVR.rbf", 12, 10, "es")    ### add column "pred.mean", "pred.error" and use function do boosting


fn.plot.model(model.SVR.rbf.6f$mean, model.SVR.rbf.6f$sd, data.training$es)    #### plot data.training(47 observation) after boosting, i.e., original observation
points(iteration1$pred.mean ~ iteration1$es, xlab = "Measured Values", ylab = "Predicted Values",     ### add points(after boosting) on former plot, i.e., new four observation 
       pch = 21, col = "red", cex = 1.5, bg="red", xlim = c(0,0.4), ylim = c(0, 0.4))
arrows(iteration1$es, iteration1$pred.mean - 0.5*iteration1$pred.error, iteration1$es, iteration1$pred.mean + 0.5*iteration1$pred.error, length = 0.08, angle = 90, code = 3, col = "red")




################ exclude new4 observation #################
t.data.training = data.training[-c(42,43,44,45),]

############### use 41(not include new4) observation to get mean and sd ###########
set.seed(18)
model.SVR.rbf.6f.new4 = fn.boot.prop.mean.error(t.data.training, t.data.training, "SVR.rbf", 18, 10, property)
fn.plot.model(model.SVR.rbf.6f.new4$mean, model.SVR.rbf.6f.new4$sd, t.data.training$es)

set.seed(18)
fn.cv.svr.rbf(t.data.training)    ### select best(minimal) cv.error
cv.error.models = rbind(cv.error.models, c("svr.rbf.6f.new4", 0.0004345112))




