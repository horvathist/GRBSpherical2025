gxyz=read.table("GRB280z04mr5csak280.csv",sep=",",header=T)
# z542,gal,gab,lg1pz,jor,sinb,cosb,gz,gx,gy
cul<-read.table('./cul76253.csv', header=F)

for(i28 in seq(1, 280, by = 1)) { 
gxyz$z542[i28]=gxyz$gz[i28]/gxyz$jor[i28]
gxyz$gal[i28]=gxyz$gx[i28]/gxyz$jor[i28]
gxyz$gab[i28]=gxyz$gy[i28]/gxyz$jor[i28]
}
jorjo<-gxyz$jor[sample(1:280)]

for(i28 in seq(1, 280, by = 1)) { 
gxyz$gz[i28]=gxyz$z542[i28]*jorjo[i28]
gxyz$gx[i28]=gxyz$gal[i28]*jorjo[i28]
gxyz$gy[i28]=gxyz$gab[i28]*jorjo[i28]
}
#Gcr<-gxyz[sample(1:280),]
szam01<-matrix(nrow = 76253, ncol = 17)
for(ifut in seq(1, 8, by = 1)) {
  gr2=0.098+0.001*ifut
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
for (i in seq(1, 8)) {
  szam01[,i+9]<- szam01[order(szam01[,i]),i]
}
write.csv(szam01, "100d099t106d00.csv")  
#print("vege")
