remotes::install_github("tdhock/directlabels@weights")
library(data.table)
requireNamespace("monotone.iterations")
(pkg.dt <- rowwiseDT(
  pkg=, prefix=,
  "monotone", "monotoneC",
  "directlabels", "isoreg_dp_weights"
)[, fun := paste0(prefix, "_iterations")][])
(expr.list <- atime::atime_grid(
  list(fun=pkg.dt$fun),
  legacy=.C(
      fun,
      n = as.integer(N),
      x = as.double(d),
      w = as.double(rep(1, N)),
      iterations = as.integer(rep(-1L, N)),
      PACKAGE = "monotone.iterations"
  )$x
))
names(expr.list) <- gsub("fun=|_iterations", "", names(expr.list))
(ares <- atime::atime(
  setup={
    set.seed(1)
    t <- sort(runif(N, 0, 2 * N))
    h <- rep(0.5, N)
    L <- cumsum(c(0,h[-N])+h)
    d <- t - L
  },
  isoreg_dp_weights={
    lout <- directlabels::isoreg_dp_weights(d)
    lout$solution$mean
  },
  isoreg_dp={
    directlabels::isoreg_dp(d)
  },
  result=function(x)data.table(solution=list(if(length(x)<1000)x else NA_real_)),
  expr.list=expr.list))
sol.long <- ares$measurements[
, data.table(value=solution[[1]])[, index := .I]
, by=.(N, expr.name)]
sol.wide <- dcast(sol.long, N + index ~ expr.name)
sol.ref <- melt(sol.wide, id.vars=c("N","index","isoreg_dp"), na.rm=TRUE)[, diff := value-isoreg_dp][]
sol.ref[order(-abs(diff))]
saveRDS(ares, "figure-atime-directlabels-legacy-data.rds")

