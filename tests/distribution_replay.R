library(scmopencore)
file <- system.file("extdata","distribution_replay.json",package="scmopencore",mustWork=TRUE)
case <- jsonlite::fromJSON(file,simplifyVector=FALSE)
base <- plan_partner_rebalance(case)
a <- base$policies
stopifnot(base$status=="OK",base$excluded_stock==8,a$coordinated$on_time_orders==1,
          a$coordinated$transferred_units==2,a$coordinated$daily[[1]]$in_transit==2,
          a$coordinated$operating_cost_eur=="2",a$fifo$open_orders==1,a$fifo$late_firm_unit_days==6,
          a$local_eoq$purchase_cash_eur=="240",a$local_reorder_point$late_firm_unit_days==2)
for(p in a) stopifnot(base$opening_available+p$purchased_units==p$ending_on_hand+p$ending_transit+p$firm_units+p$spot_units)
shock <- case
shock$distribution_replay$realized_periods[[1]]$receipt_transit_days <- 8
shock$distribution_replay$realized_periods[[1]]$customer_spot_pcs <- 7
b <- plan_partner_rebalance(shock)$policies
first <- function(x) Filter(function(y) y$day==0,x$dispatches)
for(k in names(a)) stopifnot(identical(first(a[[k]]),first(b[[k]])))
stopifnot(b$local_eoq$open_orders==1,b$local_eoq$ending_transit>=24,b$local_eoq$daily[[1]]$spot_lost==7)
x <- case$distribution_replay
x$forecast <- list(list(material="PART",site="B",day=1,qty=2,known_day=0),
                   list(material="PART",site="B",day=1,qty=5,known_day=1))
x$open_receipts <- list(list(id="PO",material="PART",site="B",qty=2,expected_day=1,arrival_day=1,known_day=0))
result <- function(x) plan_partner_rebalance(list(distribution_replay=x))
p <- result(x)$policies$coordinated
stopifnot(p$daily[[1]]$unconsumed_forecast_remaining==0,p$daily[[2]]$gross_forecast_remaining==5,
          p$daily[[2]]$unconsumed_forecast_remaining==3,p$daily[[1]]$transferred_units==0,
          p$daily[[1]]$purchased_units==0,p$on_time_orders==1,p$firm_units==2,p$spot_units==0)
x$event_history <- list(list(id="E",entity="O1",field="due",valid_from=0,known_from=1,value=0))
stopifnot(result(x)$policies$coordinated$on_time_orders==0)
x$open_receipts[[1]]$site <- "C"
stopifnot(result(x)$status=="ERROR")
