#data.virtual.raw = read.csv("/Users/Administrator/Desktop/virtualspace.csv")
#data.virtual = data.virtual.raw[,9:14]

#data.training = data.training1[,c("rA", "rB", "AENeV", "BENeV", "AENP", "BENP", "es")]
#data.training = rbind(data.training, iteration1)

data.virtual.rbf = read.csv("C:/Users/HP/Desktop/试验/data.virtual.1.csv")
source("functions.R")
library(randomForest)
library(e1071)
data.virtual.rbf$ei = (658.813*data.virtual.rbf$Ti + 737.129*data.virtual.rbf$Ni + 658.519*data.virtual.rbf$Hf )
data.virtual.rbf$vep = (95.2*data.virtual.rbf$Ti + 42*data.virtual.rbf$Ni  + 81*data.virtual.rbf$Hf )
data.virtual.rbf$ef = (18.7*data.virtual.rbf$Ti + 17.2*data.virtual.rbf$Ni + 25.5*data.virtual.rbf$Hf )

#dim(data.virtual.rbf)
#colnames(data.virtual.rbf)[15] = c("ACVW")
#str(data.virtual.rbf)
#write.csv(data.virtual.rbf,"data.virtual.rbf.csv")
#data.virtual.pre = data.virtual.rbf[,c("ei","vep","ef")]
#data.virtual.rbf[, "t"] = data.virtual.rbf$rA/data.virtual.rbf$rB

#data.virtual.rbf[,"es"] = NA
#data.virtual.pre[,"ID"] = row.names(data.virtual.pre)

data.training1=read.csv("C:/Users/HP/Desktop/试验/热滞后/features-delta.T.csv")
data.training=data.training1[,c("ei","vep","ef","es")]
                                  ####### selector = prediction#######
set.seed(11)
#data.virtual.pre[,"pred.svr.rbf"] = fn.model.svr.rbf(data.training, data.virtual.pre)
#data.pre=cbind(data.virtual.rbf[,c(2:7)],data.virtual.pre)
#write.csv(data.pre,"data.virtual.pre.rbf.csv")
#data.virtual.raw[which.max(data.virtual$pred.svr.rbf), ]
#data.virtual.pre[which.min(data.virtual.pre$pred.svr.rbf), ]

# bootstraping to obtain the mean and sd
data.virtual.mean.error.rf = fn.boot.es.mean.error(data.training, data.virtual.rbf[,c("ei","vep","ef")], "rf", 11, 25, 10)
#data.virtual.mean.error.svr.rbf = data.frame(data.virtual.mean.error.svr.rbf)

data.bootstrap = cbind(data.virtual.rbf, data.virtual.mean.error.rf)
write.csv(data.bootstrap,"data.virtual.bootstrap.thermol.csv")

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



########################################## poly ###############################################

data.virtual.poly1 = read.csv("/Users/Administrator/Desktop/electrostrain/virtualspace1.csv")
data.virtual.poly2 = read.csv("/Users/Administrator/Desktop/electrostrain/virtualspace2.csv")
data.virtual.poly = cbind(data.virtual.poly1, data.virtual.poly2)
data.virtual.poly[, "t"] = (data.virtual.poly$rA + 140)/(1.4142*(data.virtual.poly$rB + 140)) 
data.virtual.poly[, "EN"] = data.virtual.poly$AENeV/data.virtual.poly$BENeV
data.virtual.poly[, "ENP"] = data.virtual.poly$AENP/data.virtual.poly$BENP
#colnames(data.virtual.rbf)[15] = c("ACVW")
data.virtual.poly = data.virtual.poly[,-c(9:15, 17)]
#data.virtual.rbf[, "t"] = data.virtual.rbf$rA/data.virtual.rbf$rB

data.virtual.poly[,"es"] = NA
data.virtual.poly[,"ID"] = row.names(data.virtual.poly)

# selector = prediction
set.seed(7)

data.virtual.poly[,"pred.poly"] = fn.model.poly.123121(data.training, data.virtual.poly)
data.virtual.poly[which.max(data.virtual.poly$pred.poly),]



# bootstraping to obtain the mean and sd
data.virtual.mean.error.poly = fn.boot.es.mean.error(data.training, data.virtual.poly, "poly123121", 27, 10, 100)
data.virtual.poly = cbind(data.virtual.poly, data.virtual.mean.error.poly)
#data.virtual.mean.error.poly[1:10,]
# selector = mean
#data.virtual.raw[which.max(data.virtual$mean),]
data.virtual.poly[which.max(data.virtual.poly$mean),]



# calculate the expected improvement (EI)
data.virtual.poly = fn.EI(data.training, data.virtual.poly)

# selector = ego
#data.virtual.raw[which.max(data.virtual$ei.ego),]
data.virtual.poly[which.max(data.virtual.poly$ei.ego),]


# selector = kg
#data.virtual.raw[which.max(data.virtual$ei.kg),]
data.virtual.poly[which.max(data.virtual.poly$ei.kg),]

iteration1.poly = data.virtual.poly[which.max(data.virtual.poly$pred.poly),]
iteration1.poly = rbind(iteration1.poly,data.virtual.poly[which.max(data.virtual.poly$mean),])
iteration1.poly = rbind(iteration1.poly,data.virtual.poly[which.max(data.virtual.poly$ei.ego),])
iteration1.poly = rbind(iteration1.poly,data.virtual.poly[which.max(data.virtual.poly$ei.kg),])
row.names(iteration1.poly) = c("prediction", "mean", "ego", "kg")

write.csv(iteration1.poly, file = "iteration1.poly.csv")

################################################### Gboosting #####################################################

data.virtual.Gboosting1 = read.csv("/Users/Administrator/Desktop/electrostrain/virtualspace1.csv")
data.virtual.Gboosting2 = read.csv("/Users/Administrator/Desktop/electrostrain/virtualspace2.csv")
data.virtual.Gboosting = cbind(data.virtual.Gboosting1, data.virtual.Gboosting2)
data.virtual.Gboosting[, "t"] = (data.virtual.Gboosting$rA + 140)/(1.4142*(data.virtual.Gboosting$rB + 140)) 
data.virtual.Gboosting[, "EN"] = data.virtual.Gboosting$AENeV/data.virtual.Gboosting$BENeV
data.virtual.Gboosting[, "ENP"] = data.virtual.Gboosting$AENP/data.virtual.Gboosting$BENP
#colnames(data.virtual.rbf)[15] = c("ACVW")
data.virtual.Gboosting = data.virtual.Gboosting[,-c(9:15, 17)]


data.virtual.Gboosting[,"es"] = NA
data.virtual.Gboosting[,"ID"] = row.names(data.virtual.Gboosting)

# selector = prediction
set.seed(21)

data.virtual.Gboosting[,"pred.Gboosting"] = fn.model.Gboosting.6f(data.training, data.virtual.Gboosting)
data.virtual.Gboosting[which.max(data.virtual.Gboosting$pred.Gboosting),]



# bootstraping to obtain the mean and sd
data.virtual.mean.error.Gboosting = fn.boot.es.mean.error(data.training, data.virtual.Gboosting, "Gboosting", 49, 10, 75)
data.virtual.Gboosting = cbind(data.virtual.Gboosting, data.virtual.mean.error.Gboosting)
#data.virtual.mean.error.Gboosting[1:10,]
# selector = mean
#data.virtual.raw[which.max(data.virtual$mean),]
data.virtual.Gboosting[which.max(data.virtual.Gboosting$mean),]



# calculate the expected improvement (EI)
data.virtual.Gboosting = fn.EI(data.training, data.virtual.Gboosting)

# selector = ego
#data.virtual.raw[which.max(data.virtual$ei.ego),]
data.virtual.Gboosting[which.max(data.virtual.Gboosting$ei.ego),]


# selector = kg
#data.virtual.raw[which.max(data.virtual$ei.kg),]
data.virtual.Gboosting[which.max(data.virtual.Gboosting$ei.kg),]

iteration1.Gboosting = data.virtual.Gboosting[which.max(data.virtual.Gboosting$pred.Gboosting),]
iteration1.Gboosting = rbind(iteration1.Gboosting, data.virtual.Gboosting[which.max(data.virtual.Gboosting$mean),])
iteration1.Gboosting = rbind(iteration1.Gboosting, data.virtual.Gboosting[which.max(data.virtual.Gboosting$ei.ego),])
iteration1.Gboosting = rbind(iteration1.Gboosting, data.virtual.Gboosting[which.max(data.virtual.Gboosting$ei.kg),])
row.names(iteration1.Gboosting) = c("prediction", "mean", "ego", "kg")

write.csv(iteration1.Gboosting, file = "iteration1.Gboosting.csv")

