
gxyz=read.table("GRB280z04mr5csak280.csv",sep=",",header=T)

cul<-read.table('./cul76253.csv', header=F)

szam01<-matrix(nrow = 76253, ncol = 208)

for(ifut in seq(1, 104, by = 1)) {
  gr2=0.296+0.001*ifut
  for(i in seq(1, 76253, by = 1)) {
    iszam=0
    for(ig in seq(1, 280, by = 1)) {
      rig2=1.0*(gxyz$gz[ig]+cul[i,3])*(gxyz$gz[ig]+cul[i,3])+(gxyz$gy[ig]-cul[i,2])*(gxyz$gy[ig]-cul[i,2])+(gxyz$gx[ig]-cul[i,1])*(gxyz$gx[ig]-cul[i,1])
      if(gr2>rig2){iszam<-iszam+1 }
    } 
    szam01[i,ifut]<-iszam
  }
#  print(ifut)
}  
for (i in seq(1, 104)) {
  szam01[,i+104]<- szam01[order(szam01[,i]),i]
}

write.csv(szam01, "297d100u400sz76.csv")  
#print("vege")
