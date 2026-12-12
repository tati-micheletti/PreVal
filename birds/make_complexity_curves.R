# NEW small figure script (2026-12-09): realised loss against ALL covariate levels, one curve per regime.
# Numbers come straight from reported_realized.csv (measure == "realized"); no subtraction, no anchor level.
root <- file.path("..","outputs","birds_v4","results","v4")
sp <- c(Chloris_chloris="Greenfinch", Dendrocopos_major="Great spotted woodpecker")
reg <- c(FutureTainted="Status quo, same places", FutureUnseen="Future-only, same places",
         FutureTaintedSpatial="Status quo, new places", FutureUnseenSpatial="Future-only, new places")
col <- c("grey40","black","#c0504d","#4f6a92"); lty <- c(1,1,2,2)
out <- file.path("..","outputs","birds_v4","complexity_curves_realised.csv")
d <- do.call(rbind, lapply(names(sp), function(s) {
  x <- read.csv(file.path(root,s,"run_spatialTest","analysis","reported_realized.csv"))
  x <- x[x$measure=="realized", c("typeValidation","complexity","estimate","lo","hi","nYears")]
  x$species <- s; x }))
stopifnot(all(d$nYears==14), all(d$typeValidation %in% names(reg)))
write.csv(d, out, row.names=FALSE)
pdf(sub("csv","pdf",out), width=9, height=4.2)
par(mfrow=c(1,2), mar=c(4,4,2,1), las=1)
for (s in names(sp)) {
  x <- d[d$species==s,]; lv <- sort(unique(x$complexity))
  plot(NA, xlim=range(seq_along(lv))+c(-.2,.2), ylim=range(x$lo,x$hi)+c(0,0.35*diff(range(x$lo,x$hi))), xaxt="n", xlab="Number of covariates", ylab="Realised loss", main=sp[s], bty="l")
  axis(1, seq_along(lv), lv)
  for (i in seq_along(reg)) { y <- x[x$typeValidation==names(reg)[i],]; y <- y[order(y$complexity),]
    k <- match(y$complexity, lv); arrows(k,y$lo,k,y$hi,length=.02,angle=90,code=3,col=col[i]); lines(k,y$estimate,col=col[i],lty=lty[i],lwd=2); points(k,y$estimate,pch=19,cex=.6,col=col[i]) }
  if (s==names(sp)[1]) legend("top", reg, col=col, lty=lty, lwd=2, bty="n", cex=.65, ncol=2)
}
dev.off()
