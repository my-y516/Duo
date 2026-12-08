data.virtual = matrix(, 10^7, 6)
colnames(data.virtual) = c("Ti", "Ni", "Hf")
i = 1
l = 0.1
repeat{
 x = 0
  repeat{
    k = 0
     repeat{
       h = 0
    repeat{
      data.virtual[i, "Cu"] = x
      data.virtual[i, "Fe"] = k
      data.virtual[i, "Cr"] = h
      data.virtual[i, "Hf"] = l
      data.virtual[i, "Ti"] = 0.5-l
      data.virtual[i, "Ni"] = 0.5-x-k-h
      i = i + 1
       if(h > 0.02) break()
      h = h + 0.005}
      
      if(k > 0.05) break()
      k = k + 0.005}
   
       if(x > 0.05) break()
       x = x + 0.005}
    
if(l > 0.25) break()
l =l+ 0.005
}
data.virtual.f = na.omit(data.virtual) 
data.virtual.f = unique(data.virtual.f)
#data.virtual.f = data.virtual.f*100
#输出
write.csv(data.virtual.f, "data.virtual.1.csv")

####################
data.virtual = read.csv("data.virtual.csv")
data.virtual = data.virtual[, c("Ti", "Ni", "Hf")]
data.virtual = features(data.virtual)
