library(scmopencore)

example_path <- system.file("examples","replenishment_replay.R",package="scmopencore",mustWork=TRUE)
sys.source(example_path,envir=environment())
for (name in c("forecast","control")) {
    v <- replay[[name]]
    prior <- 1
    for (p in v$periods) {
        stopifnot(as.numeric(p$opening_stock)==prior,
                  as.numeric(p$closing_stock)==prior+as.numeric(p$receipts)-as.numeric(p$on_time_qty))
        prior <- as.numeric(p$closing_stock)
    }
    stopifnot(v$periods[[1L]]$known_opening_orders[["po-17"]]$qty=="3",
              v$periods[[2L]]$known_opening_orders[["po-17"]]$qty=="2",
              v$periods[[3L]]$opening_order_receipts[["po-17"]]=="2",
              isTRUE(all.equal(as.numeric(v$finance_cost),as.numeric(v$capital_periods)*0.01)))
}
p <- policy
p$opening_stock <- 0
p$opening_orders <- list()
p$minimum_order <- 0
p$lot_multiple <- 1
p$protection_periods <- 3L
p$lead_time <- 1L
grid <- demand_backtest(c(0,0,1,1),list(2L),list(1L),"moving_average",3L,inventory_replay=p)
stopifnot(grid$status=="OK",grid$value$inventory_replay$forecast$ordered_qty=="1")
original <- demand_backtest(c(0,0,1,1),list(2L),list(1L),"moving_average",3L)
stopifnot(identical(grid$value$predictions,original$value$predictions),identical(grid$value$metrics,original$value$metrics))
