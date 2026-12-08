
##################### library ################
library(corrgram)
library(e1071)
#library(GPareto)
library(DiceKriging)
library(DiceOptim)
setwd("~/Documents/yuanruihao/工作资料/XJTU/数据_文章/drafts/not-finished/multi_objective/strain-delta T_data/RuiHao-MO/GPareto")
source("Features-alloy.R")
data.raw = read.csv("strain-delta-T.csv")

str(data.raw)
data.raw = data.raw[, c("Ti", "Ni", "Cu", "Fe", "Pd", "Hf", "Delta.T", "Strain")]
data.train = features(data.raw)

data.training = data.train[, c("cs", "arc", "mr", "en", "ven", "dor", "Delta.T", "Strain")]
data.training[, "Strain"] = -data.training$Strain
#colnames(data.training)[7] = "es"
data.training.tt = data.train[, c("Ti", "Ni", "Cu", "Fe", "Pd", "Hf")]
str(data.training)

corrgram(data.training[, ], order = T, lower.panel = panel.shade, upper.panel = panel.pie)

correlation = cor(data.training[, ],  method = "pearson")
correlation[which(abs(correlation) >= 0.97)] = "T"

##################################### d33-Tc Try ###############################
data.training = read.csv("data.pareto.csv")
data.training = data.training[, -1]
colnames(data.training)[7:8] = c("Delta.T", "Strain")
data.training[, "Delta.T"] = -data.training[, "Delta.T"]
data.training[, "Strain"] = -data.training[, "Strain"]
################################################################################
library(corrgram)
library(e1071)
library(GPareto)
library(DiceKriging)
library(DiceOptim)
#---------------------------------------------------------------------------
# EHI calculated
#---------------------------------------------------------------------------
set.seed(25468)

n = dim(data.training)[1]
A = sample(n, 10, replace = F)
B = as.numeric(row.names(data.training[-A, ]))

##################################### modle for targeted property 1 ############################
covtype = c("gauss", "powexp" ,"matern5_2", "matern3_2", "exp") 
for (i in 1:5) {
  mf.th <- km(~., design = data.training[A, c("en", "ven")], response = data.training[A, 7], covtype = covtype[i], control=list(trace=FALSE))
  prediction.th = predict.km(mf.th, data.training[B, c("en", "ven")], "UK")

  plot(data.training[B, "Delta.T"], prediction.th$mean, xlim = c(0, 50), ylim = c(0, 50), main = paste0("TH", "-", covtype[i]))
  arrows(data.training[B, "Delta.T"], prediction.th$mean - 0.5*prediction.th$sd, data.training[B, "Delta.T"], prediction.th$mean + 0.5*prediction.th$sd, 
         length = 0.08, angle = 90, code = 3, col = "darkblue")
  abline(0, 1, col = "red")
  
  ##################### Leave one out error ######################
  Loov.mean.sd = leaveOneOut.km(mf.th, "UK", trend.reestim=FALSE)
  Loov.error = data.frame(data.training[A, 7], Loov.mean.sd)
  MSE.Loo = sum((Loov.error$data.training.A..7.- Loov.error$mean)^2)/dim(data.training[A, ])[1]
  print(MSE.Loo)
  
}


##################################### modle for targeted property 2 ############################

covtype = c("powexp", "matern5_2", "matern3_2", "exp") 

for (i in 1:4) {
  
mf.strain <- km(~., design = data.training[A, c("arc", "dor")], response = data.training[A, 8], covtype = covtype[i])
prediction.strain = predict.km(mf.strain, data.training[B, c("arc", "dor")], "UK")

plot(data.training[B, "Strain"], prediction.strain$mean, xlim = c(-200, 10), ylim = c(-200, 10), main = paste0("Strain", "", covtype[i]))
arrows(data.training[B, "Strain"], prediction.strain$mean - 0.5*prediction.strain$sd, data.training[B, "Strain"], prediction.strain$mean + 0.5*prediction.strain$sd, 
       length = 0.08, angle = 90, code = 3, col = "darkblue")
abline(0, 1, col = "red")

##################### Leave one out error ######################
Loov.mean.sd = leaveOneOut.km(mf.strain, "UK", trend.reestim=FALSE)
Loov.error = data.frame(data.training[A, 8], Loov.mean.sd)
MSE.Loo = sum((Loov.error$data.training.A..8.- Loov.error$mean)^2)/dim(data.training[A, ])[1]
print(MSE.Loo)

}

############################ plot ###################### 
Front_Pareto <- t(nondominated_points(t(data.training[, c("Delta.T", "Strain")])))
plot(data.training[A, ]$Delta.T, data.training[A, ]$Strain, xlim = c(0, 100), ylim = c(-500, 10))
points(Front_Pareto[, 1], Front_Pareto[, 2], col = "red")

points(prediction.th$mean, prediction.strain$mean, col = "blue")

arrows( prediction.th$mean - 0.5*prediction.th$sd, prediction.strain$mean, prediction.th$mean + 0.5*prediction.th$sd, prediction.strain$mean, 
       length = 0.08, angle = 90,  code = 3, col = "green")
arrows(prediction.th$mean, prediction.strain$mean - 0.5*prediction.strain$sd, prediction.th$mean, prediction.strain$mean + 0.5*prediction.strain$sd, 
       length = 0.08, angle = 90, code = 3, col = "darkblue")

#############################################################################################################
######################################### Expected improvement calculated ###################################
EHI_grid <- apply(data.training[B,  c("arc", "dor")], 1, crit_EHI, model = list(mf.th, mf.strain),
                  critcontrol = list(refPoint = c(100,100)))

prediction.th$mean
prediction.strain$mean
EHI_grid

nice = data.frame(prediction.th$mean, prediction.strain$mean, EHI_grid)
nice[which.max(nice$EHI_grid), ]





