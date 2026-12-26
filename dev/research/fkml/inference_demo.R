# From the repository root, pass a PNG destination as the only argument.
source("dev/research/fkml/fkml.R")
source("dev/research/fkml/inference.R")
dest <- commandArgs(TRUE)
stopifnot(length(dest)==1)
set.seed(42)
x <- rfkml(300,a=-.7,b=.8)
band <- fkml_band(x)
region <- fkml_region(band,128)
print(region$bounds)
fit <- suppressWarnings(mlfkml(x))
print(fit[c("status","coefficients")])
g <- seq(-1,1,by=.05)
p <- outer(g,g,Vectorize(function(a,b) {
  set.seed(8) # common simulations over the grid
  fkml_shape_test(x,a,b,999)$p.value
}))
print(c(truth=p[7,37],uniform=p[41,41],logistic=p[21,21]))
png(dest,width=1440,height=830,res=145)
par(mfrow=c(1,2),mar=c(4,4,3,1),oma=c(2,0,3,1),fg="#20384A",
    col.axis="#20384A",col.lab="#20384A",col.main="#20384A",las=1)
for (side in 1:2) {
  plot(0,type="n",xlim=c(-1,1),ylim=c(-1,1),asp=1,xlab="Left shape   a",
       ylab="Right shape   b",main=c("Continuous outer region","Monte Carlo test grid")[side])
  if (side==1) with(region$cells,rect(a.lo,b.lo,a.hi,b.hi,col="#A0DFD1",border="#A0DFD1"))
  abline(v=.5,h=.5,col="#9DABB6",lty=3)
  abline(0,1,col="#9DABB6",lty=2)
  if (side==2) points(expand.grid(g,g),pch=15,cex=.54,
                     col=ifelse(as.vector(p)>.05,"#008376","#E1E6EA"))
  points(-.7,.8,pch=4,lwd=2.5,cex=1.4,col="#993600")
  points(fit$coefficients[3],fit$coefficients[4],pch=1,lwd=2,cex=1.5,col="#142B57")
}
mtext("FKML shape inference   /   n = 300,  95% level",side=3,outer=TRUE,
      font=2,col="#20384A",cex=1.25)
mtext("Teal = retained     |     Cross = truth     |     Circle = fitted candidate     |     Dashed = symmetry",
      side=1,outer=TRUE,line=.25,cex=.86,col="#20384A")
dev.off()
