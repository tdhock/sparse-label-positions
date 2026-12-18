library(ggplot2)
library(data.table)
ares <- readRDS("figure-atime-directlabels-weights-data.rds")
ares$measurements[, expr.name := sub(expr.grid, "", expr.name)]
aref <- atime::references_best(ares)

png("figure-atime-directlabels-weights.png", width=7, height=6, units="in", res=200)
plot(ares)
dev.off()

png("figure-atime-directlabels-weights-ref.png", width=8, height=6, units="in", res=200)
plot(aref)
dev.off()
