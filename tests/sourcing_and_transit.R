library(scmopencore)
file <- system.file("extdata","sourcing_and_transit.json",package="scmopencore",mustWork=TRUE)
x <- jsonlite::fromJSON(file,simplifyVector=FALSE)
d <- function(a) do.call(planning_drp,a)$value
e <- function(a) do.call(multiechelon_rebalance,a)$value
r <- d(x$drp)
stopifnot(length(r$shipments)==1,r$shipments[[1]]$lane_id=="BC",r$freight_cost=="4",r$remaining_stock_lots$L=="1")
x$drp$stock_lots[[1]]$transfer_lanes <- list("AC");x$drp$demand$C[[2]] <- 2
r <- d(x$drp)
stopifnot(r$fulfilled_units==2,length(r$shipments)==2,r$remaining_stock_lots$L=="0",
          r$stock_draws[[1]]$lane_id=="AC")
x$drp$lanes[[1]]$eligible <- list(FALSE,TRUE)
stopifnot(d(x$drp)$unmet$C[[2]]=="1")
r <- e(x$loss)
stopifnot(all(vapply(r$network_ledger,"[[",0,"ending_transit")==c(3,3,0)),
          all(vapply(r$network_ledger,"[[",0,"transit_loss")==c(0,0,1)),
          r$network_ledger[[3]]$arrivals==2,r$total_cost=="3")
for(v in r$network_ledger) stopifnot(v$opening_on_hand+v$opening_transit+v$receipts==
  v$served+v$ending_on_hand+v$ending_transit+v$transit_loss)
r <- e(x$comparison);z <- r$comparison
stopifnot(r$transfers[[1]]$lane=="BC",r$total_cost=="-6",r$without_transfer_cost=="10",
          z$transfers[[1]]$lane=="AC",z$total_cost=="2",z$network_savings=="8")
x$comparison$dated$comparison_policy <- NULL
x$comparison$dated$comparison_dispatches <- list(list(lane="AC",ship_day=0,sent=1))
stopifnot(e(x$comparison)$comparison$total_cost=="2")
x$comparison$opening$A <- 0
stopifnot(e(x$comparison)$comparison$status=="INFEASIBLE")

x$loss$lanes[[1]]$received_lot <- 0
x$loss$dated$comparison_dispatches <- list(list(lane="AB",ship_day=0,sent=3))
p <- e(x$loss)
stopifnot(length(p$transfers)==0,p$comparison$network_ledger[[3]]$transit_loss==3,
          p$comparison$unmet$B[[3]]==2,p$comparison$total_cost=="19")
