library(ggplot2)
library(data.table)
ares <- readRDS("figure-atime-directlabels-legacy-data.rds")
#ares$measurements[, expr.name := sub(expr.grid, "", expr.name)]
aref <- atime::references_best(ares)

png("figure-atime-directlabels-legacy.png", width=7, height=6, units="in", res=200)
plot(ares)
dev.off()

apred <- predict(aref)
png("figure-atime-directlabels-legacy-pred.png", width=8, height=6, units="in", res=200)
plot(apred)
dev.off()
