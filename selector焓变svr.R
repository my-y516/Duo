data.virtual.rbf = read.csv("C:/Users/HP/Desktop/试验/data.virtual.1.csv")
source("functions.R")
library(e1071)
library(randomForest)
data.virtual.rbf$VEC = (4*data.virtual.rbf$Ti + 10*data.virtual.rbf$Ni + 4*data.virtual.rbf$Hf )
data.virtual.rbf$ee = (0.4468*data.virtual.rbf$Ti + 1.095*data.virtual.rbf$Ni  + 1.6649*data.virtual.rbf$Hf )
data.virtual.rbf$nma = (0.0044*data.virtual.rbf$Ti + 0.0026*data.virtual.rbf$Ni + 0.02*data.virtual.rbf$Hf )

#dim(data.virtual.rbf)
#colnames(data.virtual.rbf)[15] = c("ACVW")
#str(data.virtual.rbf)
#write.csv(data.virtual.rbf,"data.virtual.rbf.enthoply.csv")
#data.virtual.pre = data.virtual.rbf[,c("ei","vep","ef")]
#data.virtual.rbf[, "t"] = data.virtual.rbf$rA/data.virtual.rbf$rB

#data.virtual.rbf[,"es"] = NA
#data.virtual.pre[,"ID"] = row.names(data.virtual.pre)

#data.training2 = read.csv("C:/Users/HP/Desktop/多目标/迭代1/焓变实验成分4个.csv")
#data.training2$VEC = (4*data.training2$Ti + 10*data.training2$Ni + 4*data.training2$Hf )
#data.training2$ee = (0.4468*data.training2$Ti + 1.095*data.training2$Ni  + 1.6649*data.training2$Hf )
#data.training2$nma = (0.0044*data.training2$Ti + 0.0026*data.training2$Ni + 0.02*data.training2$Hf )
#data.training2=data.training2[,c("VEC","ee","nma","es")]
data.training = read.csv("C:/Users/HP/Desktop/试验/焓变/features-delta.H.csv")
data.training = data.training [,c("VEC","ee","nma","es")]
#data.training=rbind(data.training1,data.training2)
####### selector = prediction#######
set.seed(11)
data.virtual.pre[,"pred.svr.rbf"] = fn.model.svr.rbf(data.training, data.virtual.pre)
data.pre=cbind(data.virtual.rbf[,c(2:7)],data.virtual.pre)
write.csv(data.pre,"data.virtual.pre.rbf.csv")
#data.virtual.raw[which.max(data.virtual$pred.svr.rbf), ]
data.virtual.pre[which.min(data.virtual.pre$pred.svr.rbf), ]

# bootstraping to obtain the mean and sd
data.virtual.mean.error.svr = fn.boot.es.mean.error(data.training, data.virtual.rbf[,c("VEC","ee","nma")], "SVRrbf", 11,20,10)
#data.virtual.mean.error.svr.rbf = data.frame(data.virtual.mean.error.svr.rbf)

data.bootstrap = cbind(data.virtual.rbf, data.virtual.mean.error.svr)
write.csv(data.bootstrap,"data.virtual.bootstrap.rbf.entholpy.csv")

##### selector = mean########
#data.virtual.raw[which.max(data.virtual$mean),]
#data.virtual.rbf = data.frame(data.virtual.rbf)
#data.virtual.rbf[which.min(data.virtual.rbf$mean),]
data.bootstrap[which.min(data.bootstrap$mean),]


# calculate the expected improvement (EI)
data.virtual.EI = fn.EI(data.training, data.bootstrap)
write.csv(data.virtual.EI,"data.virtual.EI.rbf.csv")

# selector = ego
#data.virtual.raw[which.max(data.virtual$ei.ego),]
data.virtual.EI[which.min(data.virtual.EI$ei.ego),]


# selector = kg
#data.virtual.raw[which.max(data.virtual$ei.kg),]
data.virtual.EI[which.min(data.virtual.EI$ei.kg),]

#write the data of maxmium es in different kinds
iteration1.rbf = data.virtual.rbf[which.min(data.virtual.rbf$pred.svr.rbf),]
iteration1.rbf = rbind(iteration1.rbf,data.virtual.rbf[which.min(data.virtual.rbf$mean),])
iteration1.rbf = rbind(iteration1.rbf,data.virtual.rbf[which.min(data.virtual.rbf$ei.ego),])
iteration1.rbf = rbind(iteration1.rbf,data.virtual.rbf[which.min(data.virtual.rbf$ei.kg),])

row.names(iteration1.rbf) = c("prediction", "mean", "ego", "kg")
write.csv(iteration1.rbf, file =  "iteration1.rbf.csv")

