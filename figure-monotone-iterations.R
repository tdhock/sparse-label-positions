library(data.table)
ares <- readRDS("figure-monotone-iterations-data.rds")
ares$measurements[, expr.name := prefix]
plot(ares)
aref <- atime::references_best(ares)
apred <- predict(aref, seconds=0.01, kilobytes=1e4, iterations=1e4)

png("figure-monotone-iterations-pred.png", width=5, height=5, units="in", res=200)
blank.dt <- rowwiseDT(
  unit=, y=,
  "kilobytes", 1e5,
  "seconds", 0.1)
plot(apred)+geom_blank(aes(
  x=1,y),
  data=blank.dt)
dev.off()

(it.compare <- dcast(ares$measurements[
, data.table(iterations=it_list[[1]])[, data.i := .I]
, by=.(N, expr.name)],
  N + data.i ~ expr.name, value.var="iterations"
  )[, diff := isoreg_dp_weights-monotoneC][])
it.compare[diff != 0]
it.compare[N==158][1:50]
it.compare[monotoneC>2]
it.compare[isoreg_dp_weights==0 & monotoneC != 0]
pattern.dt <- it.compare[, cluster := cumsum(isoreg_dp_weights==0)][isoreg_dp_weights!=0][, .(
  rows = .N,
  total_i=sum(isoreg_dp_weights),
  total_m=sum(monotoneC),
  pattern_i_m=do.call(paste, lapply(list(isoreg_dp_weights,monotoneC), paste, collapse=","))
), by=.(N, cluster)][rows>1]
(pattern.counts <- pattern.dt[, .(
  times=.N,
  min_N=min(N)
), keyby=.(total_i, total_m, rows, pattern_i_m)])
fwrite(pattern.counts, "figure-monotone-iterations-pattern-counts.csv")
fwrite(it.compare[N %in% c(100, 158)], "figure-monotone-iterations-per-row-100-158.csv")

pattern.counts[order(min_N)]
pattern.counts[total_i != total_m]
it.compare[, table(monotoneC, isoreg_dp_weights)]
(total.compare <- dcast(
  ares$measurements,
  N ~ expr.name,
  value.var="iterations"
)[, diff := isoreg_dp_weights-monotoneC][])
