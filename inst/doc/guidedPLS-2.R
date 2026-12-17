## ----data, echo=TRUE----------------------------------------------------------
library("guidedPLS")
data <- guidedPLS::toyModel("Easy")
str(data, 2)

## ----data2, echo=TRUE, fig.height=6, fig.width=6------------------------------
suppressMessages(library("fields"))
layout(c(1,2,3))
image.plot(data$Y1_dummy, main="Y1 (Dummy)", legend.mar=8)
image.plot(data$Y1, main="Y1", legend.mar=8)
image.plot(data$X1, main="X1", legend.mar=8)

## ----plssvd, echo=TRUE--------------------------------------------------------
out <- guidedPLS(X1=data$X1, X2=data$X2, Y1=data$Y1, Y2=data$Y2, k=2)

## ----plotplssvd, echo=TRUE, fig.height=4, fig.width=4-------------------------
plot(rbind(out$scoreX1, out$scoreX2), col=c(data$col1, data$col2),
pch=c(rep(2, length=nrow(out$scoreX1)), rep(3, length=nrow(out$scoreX2))))
legend("bottomleft", legend=c("XY1", "XY2"), pch=c(2,3))

## ----solver, echo=TRUE--------------------------------------------------------
fast <- guidedPLS(X1=data$X1, X2=data$X2, Y1=data$Y1, Y2=data$Y2, k=2,
    solver="qr")
ref <- guidedPLS(X1=data$X1, X2=data$X2, Y1=data$Y1, Y2=data$Y2, k=2,
    solver="svd")
all.equal(fast$res$d, ref$res$d)
# The singular vectors agree up to a common sign per component
s <- sign(colSums(fast$loadingYX1 * ref$loadingYX1))
all.equal(sweep(fast$scoreX1, 2, s, "*"), ref$scoreX1)

## ----aggrpca, echo=TRUE-------------------------------------------------------
gpls <- guidedPLS(X1=data$X1, X2=data$X2, Y1=data$Y1_dummy,
    Y2=data$Y2_dummy, k=2)
aggr <- aggrPCA(X1=data$X1, X2=data$X2, Y1=data$Y1_dummy,
    Y2=data$Y2_dummy, k=2, proj="unit")
aggr_ls <- aggrPCA(X1=data$X1, X2=data$X2, Y1=data$Y1_dummy,
    Y2=data$Y2_dummy, k=2, proj="ls")

## ----plotaggrpca, echo=TRUE, fig.height=4, fig.width=12-----------------------
layout(t(1:3))
pch <- c(rep(2, length=nrow(data$X1)), rep(3, length=nrow(data$X2)))
plot(rbind(gpls$scoreX1, gpls$scoreX2), col=c(data$col1, data$col2),
    pch=pch, main="guided-PLS")
plot(rbind(aggr$scoreX1, aggr$scoreX2), col=c(data$col1, data$col2),
    pch=pch, main="aggrPCA (unit)")
plot(rbind(aggr_ls$scoreX1, aggr_ls$scoreX2), col=c(data$col1, data$col2),
    pch=pch, main="aggrPCA (ls)")

## ----sessionInfo, echo=FALSE--------------------------------------------------
sessionInfo()

