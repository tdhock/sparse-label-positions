library(data.table)
library(ggplot2)
if(!requireNamespace("monotone.iterations")){
  pak::pak("tdhock/monotone.iterations")
}
(pkg.dt <- rowwiseDT(
  pkg=, prefix=,
  "monotone", "monotoneC",
  "directlabels", "isoreg_dp_weights"
)[, fun := paste0(prefix, "_iterations")][])
(expr.list <- atime::atime_grid(
  list(fun=pkg.dt$fun),
  isoreg=.C(
      fun,
      n = as.integer(N),
      x = as.double(x),
      w = as.double(rep(1, N)),
      iterations = as.integer(rep(-1L, N)),
      PACKAGE = "monotone.iterations"
  )
))
ares <- atime::atime(
  N=unique(as.integer(10^seq(0, 6, by=0.2))),
  setup={
    set.seed(1)
    lim.lo <- 0
    lim.hi <- 2*N
    target <- sort(runif(N, lim.lo, lim.hi))
    half.size <- 0.5
    h.vec <- rep(half.size, N)
    l.vec <- cumsum(c(lim.lo,h.vec[-N])+h.vec)
    x <- target-l.vec
  },
  expr.list=expr.list,
  seconds.limit = 0.01,
  result=function(L)with(L, data.table(
    it_list=list(iterations),
    iterations=sum(iterations))))
ares$measurements <- ares$measurements[pkg.dt, on="fun"]
plot(ares)

saveRDS(ares, "figure-monotone-iterations-data.rds")

