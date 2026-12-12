library(scmopencore)
file <- system.file("extdata","order_insertion_comparison.json",package="scmopencore")
base <- jsonlite::read_json(file,simplifyVector=FALSE)
r <- assess_order_insertion(base)
fine <- r$comparisons$fine
relaxed <- r$comparisons$material_mrp$with_order
stopifnot(r$status=="OK",r$decision=="ACCEPT",r$margin=="16",
          fine$operation_changes$A$after$mode=="Y",fine$existing_order_changes$booked$shift_days==0,
          r$comparisons$FIFO$contribution_delta=="-10",!relaxed$physical_feasible,
          identical(vapply(relaxed$overloads,"[[",integer(1L),"day"),c(0L,1L)))
x <- base
pooled <- r$comparisons$aggregate_capacity$with_order
stopifnot(pooled$periods[[1]]$resources$cell$used=="4",
          pooled$periods[[1]]$resources$cell$capacity=="4",!pooled$physical_feasible)
x$comparison$aggregate_period_days <- 1
daily <- assess_order_insertion(x)$comparisons$aggregate_capacity
stopifnot(daily$contribution_delta=="16",daily$with_order$physical_feasible)
x <- base
x$existing_operations[[1]]$modes[[2]] <- NULL
x$comparison$existing_orders[[1]]$late_penalty_per_day <- "3"
x$price <- "23"
r <- assess_order_insertion(x)
old <- r$comparisons$fine$existing_order_changes$booked
stopifnot(r$on_time,r$decision=="DECLINE",r$margin=="-3",old$shift_days==2,old$penalty_delta=="6")
x <- base
x$opening$part <- 1
r <- assess_order_insertion(x)
stopifnot(r$status=="INFEASIBLE",r$comparisons$material_mrp$with_order$status=="INFEASIBLE",
          r$comparisons$FIFO$with_order$status=="HEURISTIC_DEAD_END")
