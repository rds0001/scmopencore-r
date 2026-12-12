library(scmopencore)
s <- list(profile="holdout",training_series=2L,realized_demand=c(2,6,0),policy_frozen_at=0L,
  method="last",window=1L,seasonal_period=1L,
  inventory_policy=list(opening_stock=0,opening_orders=list(),lead_time=1L,protection_periods=1L,
  lot_multiple=1,minimum_order=0,safety_stock=0,control_target=4,unit_cost=5,holding_cost=1,
  finance_rate="0.1",shortage_cost=3,order_cost=1,shortage_mode="lost_sales"))
ans <- plan_replenishment(s)
a <- ans$inventory$forecast
b <- ans$inventory$control
stopifnot(ans$status=="OK",a$on_time_qty=="4",a$fill_rate=="0.5",a$total_cost=="24",a$stock_periods=="6",
          b$on_time_qty=="6",b$fill_rate=="0.75",b$total_cost=="18",b$average_stock=="2",
          ans$inventory$delta_cost=="6",unlist(lapply(ans$forecasts,"[[","forecast"))==c("2","2","6"))
v <- s
v$training_series <- rep(777,4);v$policy_frozen_at <- 3;v$window <- 4
v$observation_vintages <- list(list(period=0,known_at=0,value=6),list(period=1,known_at=1,value=30,stockout=TRUE),
  list(period=2,known_at=2,value=50,project_id="X"),list(period=3,known_at=3,value=0),
  list(period=3,known_at=4,value=4),list(period=4,known_at=4,value=2,stockout=TRUE))
ans <- plan_replenishment(v)
a <- ans$forecasts[[1]]
b <- ans$forecasts[[2]]
stopifnot(a$forecast=="0",a$moving_average=="3",a$inputs[[1]]$known_at==3L,b$inputs[[1]]$known_at==4L,
          b$inputs[[1]]$value=="4",a$history_counts$censored==1L,a$history_counts$project==1L)
v$realized_demand[3] <- 41
stopifnot(identical(ans$inventory$forecast$periods[-4L],plan_replenishment(v)$inventory$forecast$periods[-4L]))
v <- s;v$inventory_policy$opening_orders <- list(list(id="PO",arrival_day=2L,received_qty=1,
   plan=list(list(known_at=0,due_day=1,qty=2),list(known_at=1,due_day=2,qty=1))))
v$inventory_policy$shortage_mode <- "backorder";v$inventory_policy$control_target <- 2
a <- plan_replenishment(v)$inventory
for (rule in c("forecast","control")) {
  path <- a[[rule]]$periods
  stopifnot(path[[1]]$order_qty=="0",path[[2]]$closing_backlog=="2",path[[3]]$opening_order_receipts$PO=="1")
}
v <- s;v$realized_demand <- list(NULL)
stopifnot(plan_replenishment(v)$status=="UNDETERMINED")
v <- s;v$training_series <- list(list(qty=8,stockout=TRUE))
stopifnot(plan_replenishment(v)$code=="INSUFFICIENT_FORECAST_HISTORY")
v <- s;v$policy_frozen_at <- 1
stopifnot(plan_replenishment(v)$code=="ERR_HOLDOUT_POLICY_LEAKAGE")
