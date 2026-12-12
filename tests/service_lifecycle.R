library(scmopencore)
cycle <- list(delivery_days=2,core_transport_days=1,return_transport_days=1,repair_yield="0.5",sla_days=1)
fit <- service_spares(c(2,0,0,0,0,0,0),2,2,2,cycle)$value
stopifnot(fit$restored_late==2,fit$scrapped==1,fit$ending_serviceable==1,
          fit$trace[[3]]$cores_in_transit==2,fit$trace[[4]]$started==2,
          fit$trace[[6]]$return_in_transit==1,fit$trace[[7]]$released==1)
stopifnot(service_repair_availability(90,4,downtime_components=list(logistics=6))$value$availability=="0.9")
quote <- list(scenarios=list(list(id="base",weight=1,failures=list(1))),pools=list(list(id="P",initial_spares=1,
              repair_capacity=1,repair_days=1,annual_cost=0,cycle=list(delivery_days=1,core_transport_days=0,
              return_transport_days=0,repair_yield=1,sla_days=2))),target_fill=0,target_sla=1,unserved_unit_day_cost=2)
out <- price_spares_service(quote)
stopifnot(out$status=="UNDETERMINED",out$options$P$sla_rate_lower=="0",out$options$P$sla_rate_upper=="1",
          out$options$P$cost=="2",is.null(out$options$P$eligible))
item <- list(id="A",qty=1,serial_id="S",hazardous=FALSE,blocked=FALSE,owner_ok=TRUE,condition_known=TRUE,
             warranty=list(claim_day=3,valid_from=0,valid_until=4,covered=TRUE,unit_refund=6,payment_lag=2),
             release=list(option_id="repair",day=4,qty=1))
route <- list(list(id="repair",item="A",capacity=1,qualified=TRUE,disposition="repair",yield=1,unit_cost=1,unit_value=6))
fn <- function(t) service_return_disposition(list(item),route,as_of=t)$value$items$A
stopifnot(fn(3)$available_qty=="0",fn(3)$payment_day==5,fn(4)$available_qty=="1",fn(4)$net_value=="5")
item$hazardous <- TRUE
stopifnot(fn(4)$available_qty=="0",fn(4)$refund_amount=="6")
other <- item; other$id <- "B"
stopifnot(service_return_disposition(list(item,other),route,as_of=4)$status=="ERROR")
shelf <- list(order_day=1,last_order_day=1,purchase_lead=0,shelf_life=2,disposal_cost=3,
              opening_lots=list(list(id="on-hand",qty=1,expiry_day=1)))
paths <- list(list(id="s",weight=1,demand=c(0,1,1,1),returns=c(0,0,1,0),
                   return_lots=list(list(id="repaired",qty=1,day=2,expiry_day=3))))
fit <- service_last_time_buy(paths,1,2,2,10,0,100,shelf=shelf)
stopifnot(fit$value$expected_cost=="20",fit$value$scenarios$s$expired==2,fit$value$scenarios$s$expired_purchase==0)
shelf$last_order_day <- 0
stopifnot(service_last_time_buy(paths,1,2,2,10,0,100,shelf=shelf)$status=="INFEASIBLE",
          service_last_time_buy(paths,1,c(0,2),2,10,0,100,shelf=shelf)$value$qty==0)
