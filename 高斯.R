library(corrgram)
library(e1071)
library(GPareto)
library(DiceKriging)
library(DiceOptim)

set.seed(25468)
data.raw=read.csv("features-delta.T.csv")
data.training=data.raw[,c("ei","vep","delta.T")]
n = dim(data.training)[1]
A = sample(n, 20, replace = F)
B = as.numeric(row.names(data.training[-A, ]))
mf.th <- km(~., design = data.training[A, c("ei","vep")], response = data.training[A, 3], covtype ="matern3_2", control=list(trace=FALSE))
#prediction.th = predict.km(mf.th, data.training[B, c("VEC","nma")],"UK" )
prediction.th = predict.km(mf.th, data.training[B, c("ei","vep")], type = "UK")
print(prediction.th)
plot(data.training[B, "delta.T"], prediction.th$mean, xlim = c(0, 80), ylim = c(0, 80), main = paste0("GS", "-", "matern3_2"))
arrows(data.training[B, "delta.H"], prediction.th$mean - 0.5*prediction.th$sd, data.training[B, "delta.H"], prediction.th$mean + 0.5*prediction.th$sd 
       length = 0.08, angle = 90, code = 3, col = "darkblue")
abline(0, 1, col = "red")                           

Loov.mean.sd = leaveOneOut.km(mf.th, "UK", trend.reestim=FALSE)
Loov.error = data.frame(data.training[A, 3], Loov.mean.sd)
MSE.Loo = sum((Loov.error$data.training.A..3.- Loov.error$mean)^2)/dim(data.training[A, ])[1]
print(MSE.Loo)

R_R.train <- 1-sum((df.train.es$es-svr.es.train$svr.es.train)^2)/sum((df.train.es$es-mean(df.train.es$es))^2)
R_R.svr.test <- 1-sum((df.test.es$es-svr.es.test$svr.es.test)^2)/sum((df.test.es$es-mean(df.test.es$es))^2)