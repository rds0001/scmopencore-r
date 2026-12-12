# Plan whole purchasing lots with two distinct arrival times.
library(scmopencore)
file <- system.file("extdata","sourcing_calendar.json",package="scmopencore",mustWork=TRUE)
p <- jsonlite::fromJSON(file,simplifyVector=FALSE)
r <- sourcing_allocate(portfolio=p)
stopifnot(r$status=="OK")
for(order in r$value$purchases) cat(order$lane,order$quantity,order$order_day,order$arrival_days$base,"\n")
cat(r$value$purchase_cost,r$value$currency,"\n")
