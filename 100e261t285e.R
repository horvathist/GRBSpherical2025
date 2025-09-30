gxyz=read.table("GRB262z04s45U262.csv",sep=",",header=T)
# yz,cosb,yx,yy,en,gz4,gx4,gy4,tav,gz,gx,gy,tavU,enU
cul<-read.table('./cul76253.csv', header=F)

for(i28 in seq(1, 262, by = 1)) { 
gxyz$yz[i28]=gxyz$gz[i28]/gxyz$tavU[i28]
gxyz$yx[i28]=gxyz$gx[i28]/gxyz$tavU[i28]
gxyz$yy[i28]=gxyz$gy[i28]/gxyz$tavU[i28]
}
jorjo<-gxyz$tavU[sample(1:262)]

for(i28 in seq(1, 262, by = 1)) { 
gxyz$gz[i28]=gxyz$yz[i28]*jorjo[i28]
gxyz$gx[i28]=gxyz$yx[i28]*jorjo[i28]
gxyz$gy[i28]=gxyz$yy[i28]*jorjo[i28]
}
#Gcr<-gxyz[sample(1:262),]

szam01<-matrix(nrow = 76253, ncol = 51)
for(ifut in seq(1, 25, by = 1)) {
  gr2=0.260+0.001*ifut
  for(i in seq(1, 76253, by = 1)) {
    iszam=0
    for(ig in seq(1, 262, by = 1)) {
      rig2=1.*(gxyz$gz[ig]-cul[i,3])*(gxyz$gz[ig]-cul[i,3])+(gxyz$gy[ig]-cul[i,2])*(gxyz$gy[ig]-cul[i,2])+(gxyz$gx[ig]-cul[i,1])*(gxyz$gx[ig]-cul[i,1])
      if(gr2>rig2){iszam<-iszam+1 }
    } 
    szam01[i,ifut]<-iszam
  }
}  
for (i in seq(1, 25)) {
  szam01[,i+26]<- szam01[order(szam01[,i]),i]
}
write.csv(szam01, "100e261t76t285e00.csv")  
#print("vege")
