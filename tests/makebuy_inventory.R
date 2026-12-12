library(scmopencore)
model <- list(currency="EUR", discount_rate=0, demand=c(0L,3L),
    requirements=list(functional_unit="module",service_class="tested",max_lead_periods=0L),
    make=list(qualified=TRUE,functional_unit="module",service_class="tested",lead_periods=0L,
              capacity=c(2L,0L),free_capacity=c(2L,0L),unit_cost=1,opportunity_per_unit=0),
    inventory=list(holding_cost=1,firm_receipts=list(list(id="bound",arrival_period=1L,
              qty=1L,payment_period=3L,unit_cost=5))))
plan <- sourcing_make_or_buy(model=model)$value$variants$MAKE
stopifnot(plan$status=="OK",identical(vapply(plan$inventory_trace,"[[",0.0,"closing"),c(2,0)),
          identical(vapply(plan$cashflows,"[[",0.0,"cash"),c(0,-4,0,-5)),
          plan$economic_npv == -9, plan$peak_funding == 9)
smaller <- model
smaller$inventory$capacity <- c(1L,0L)
stopifnot(sourcing_make_or_buy(model=smaller)$status=="INFEASIBLE")
model$demand <- c(1L,0L)
model$inventory$opening_stock <- 1L
for(plan in sourcing_make_or_buy(model=model)$value$variants) {
    stopifnot(identical(vapply(plan$inventory_trace,"[[",0.0,"closing"),c(0,1)),plan$cash_npv== -6,plan$buy_pv_units==0)
}
model$inventory$opening_stock <- 0L
model$make$qualified <- FALSE
stopifnot(sourcing_make_or_buy(model=model)$status=="INFEASIBLE")
model$inventory$firm_receipts[[1]]$arrival_period <- 2L
stopifnot(sourcing_make_or_buy(model=model)$status=="ERROR")
for(test in list(list(100,6,"OUTSIDE_CAPACITY"),list(4,3,"FEASIBLE"),
                 list(3,3,"BETWEEN_INTEGER_QUANTITIES"),list(0,1,"COINCIDENT"))) {
    v <- sourcing_make_or_buy(1L,2L,3L,test[[1]],1,0,test[[2]])$value$pure_cost_crossing_feasibility
    stopifnot(v$status==test[[3]],v$common_capacity==2L)
}
