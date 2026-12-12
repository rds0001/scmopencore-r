library(scmopencore)
paths <- list(list(id="ordinary", prob="0.5", lead_days=1L, daily_demand=c(1,1,1,1)),
              list(id="disruption", prob="0.5", lead_days=3L, daily_demand=c(4,4,4,4)))
cycle <- inventory_safety_stock(protection_paths=paths, review_days=1L, service_probability="0.5")
stopifnot(cycle$status=="OK", cycle$value$reorder_point=="2",
          cycle$value$variance=="49", cycle$value$expected_shortage=="7")
units <- inventory_safety_stock(protection_paths=paths, review_days=1L, fill_rate_target="0.8",
                                stock_levels=c(16, 8, 2, 13, 12))
stopifnot(units$status=="OK", units$value$reorder_point=="13",
          units$value$cycle_service_probability=="0.5", units$value$expected_shortage=="1.5")
