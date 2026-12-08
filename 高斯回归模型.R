library(corrgram)
library(e1071)
library(GPareto)
library(DiceKriging)
library(DiceOptim)

set.seed(25468)
data.raw=read.csv("features-delta.H.csv")
data.training=data.raw[,c("VEC","ee","nma","delta.H")]
n = dim(data.training)[1]
A = sample(n, 20, replace = F)
B = as.numeric(row.names(data.training[-A, ]))
#A是训练集，B是测试集
##################################### modle for targeted property 1 ############################
covtype = c("powexp" ,"matern5_2", "matern3_2", "exp") 
for (i in 1:4) {
  mf.th <- km(~., design = data.training[A, c("VEC","ee","nma")], response = data.training[A, 4], covtype = covtype[i], control=list(trace=FALSE))
  prediction.th = predict.km(mf.th, data.training[B, c("VEC","ee","nma")], "UK")
  
  plot(data.training[B, "delta.H"], prediction.th$mean, xlim = c(0, 50), ylim = c(0, 50), main = paste0("TH", "-", covtype[i]))
  arrows(data.training[B, "delta.H"], prediction.th$mean - 0.5*prediction.th$sd, data.training[B, "delta.H"], prediction.th$mean + 0.5*prediction.th$sd, 
         length = 0.08, angle = 90, code = 3, col = "darkblue")
  abline(0, 1, col = "red")

  

 
    mf.th <- km(~., design = data.training[A, c("VEC","ee","nma")], response = data.training[A, 4], covtype ="powexp", control=list(trace=FALSE))
    prediction.th = predict.km(mf.th, data.training[B, c("VEC","ee","nma")],"UK" )
    print(prediction.th)
    plot(data.training[B, "delta.H"], prediction.th$mean, xlim = c(-800, 800), ylim = c(-800, 800), main = paste0("TH", "-", "exp"))
   arrows(data.training[B, "delta.H"], prediction.th$mean - 0.5*prediction.th$sd, data.training[B, "delta.H"], prediction.th$mean + 0.5*prediction.th$sd 
   length = 0.08, angle = 90, code = 3, col = "darkblue")
   abline(0, 1, col = "red")

  ##################### Leave one out error ######################
  Loov.mean.sd = leaveOneOut.km(mf.th, "UK", trend.reestim=FALSE)
  Loov.error = data.frame(data.training[A, 4], Loov.mean.sd)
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
  