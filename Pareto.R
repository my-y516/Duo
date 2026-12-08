library(corrgram)
library(e1071)
library(GPareto)
library(DiceKriging)
library(DiceOptim)
setwd("C/Users/HP/Desktop/多目标")
data.training=read.csv("virtual.deltaT-delta.H.csv")
data.raw=read.csv("delta.H-delta.T.csv")
set.seed(25468)

n = dim(data.training)[1]
A = sample(n, 7200, replace = F)
B = as.numeric(row.names(data.training[-A, ]))

Front_Pareto <- t(nondominated_points(t(data.training[, c("delta.T", "delta.H")])))
plot(data.raw$delta.T, data.raw$delta.H, xlim = c(0, 100), ylim = c(-50, 0))
points(Front_Pareto[, 1], Front_Pareto[, 2], col = "red")
write.csv(Front_Pareto,"Front_Pareto.csv")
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