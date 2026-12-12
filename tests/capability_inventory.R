library(scmopencore)
lots <- list(list(id="kept", qty=2, expiry_day=2L, disposal_right=TRUE),
             list(id="other",qty=1,expiry_day=NULL,disposal_right=FALSE))
p <- inventory_policy(c(1,2,2),lots,list(),"sS",list(reorder_point=0,order_up_to=3),1L)
stopifnot(p$value$trace[[2]]$backlog=="1", p$value$orders[[1]]$qty=="4",
          p$value$trace[[3]]$immediate=="2", p$value$ending_lots$other=="1")
s <- inventory_service_metrics(p$value$trace,c(1L,2L))
stopifnot(s$value$total_demand=="5",s$value$fill_rate=="0.8",s$value$cycle_service=="0.5")
tiers <- list(list(min_qty=1L,unit_price=10), list(min_qty=4L,unit_price=8))
d <- inventory_discount_lot(100,0,0,tiers,"all_units",1L,1L,6L)
stopifnot(d$value$qty==4,d$value$total_cost=="800")
i <- inventory_discount_lot(60,0,0,tiers,"incremental",1L,1L,6L)
stopifnot(i$value$qty==6,i$value$total_cost=="540")
t <- resilience_time_survival(rep(1,6),c(0,0,1,0,1,1),1,"1",2L)
stopifnot(t$value$first_failure==1,t$value$sustained_recovery==4,identical(t$value$temporary_recoveries,list(2L)))
world <- customer_solution_example()
hit <- resilience_disruption_impact(world,world$disruption)
stopifnot(hit$value$penalty_increase=="200",hit$value$projects[["P-C"]]$delay==5)
r <- resilience_recovery_plan(world)
stopifnot(r$value$best=="SECOND",r$value$options$SECOND$total_cost=="150")
o <- list(list(id="x",tier=1L,mandatory=FALSE,margin=3,requirements=list(m=2)))
f <- list(list(id="loss",capacity_losses=list(m=1)))
stopifnot(resilience_criticality(list(m=2),o,f)$value$failures[[1]]$margin_change=="-3")
distr <- list(list(qty=0,prob="0.75"),list(qty=8,prob="0.25"))
buffer <- inventory_safety_stock(protection_distribution=distr,service_probability="0.75")
stopifnot(buffer$status=="OK",buffer$value$reorder_point=="0",buffer$value$safety_stock=="-2",
          buffer$value$variance=="12",buffer$value$mean=="2")
lot <- inventory_newsvendor(distr,3,1,feasible_quantities=c(5,2))
stopifnot(lot$status=="OK",lot$value$qty=="2",lot$value$expected_cost=="6")
consumed <- demand_consume_forecast(list(M1=2,M2=1,M3=7),list(list(id="O",period="M2",qty=5)),
                                    period_order=c("M1","M2","M3"),backward=1L,forward=1L)
stopifnot(consumed$value$total_requirement=="10",length(consumed$value$consumption)==3L,
          consumed$value$periods$M3$remaining_forecast=="5")
# Changing the price upward exercises an incremental bracket with a negative carryover.
tiers_up <- list(list(min_qty=1,unit_price=2),list(min_qty=4,unit_price=7))
for (fees in c(0,3,44)) {
  fit <- inventory_discount_lot(27,fees,"0.4",tiers_up,"incremental",2,2,10000000)
  q <- seq(2,100,2)
  spend <- 2*pmin(q,3)+7*pmax(q-3,0)
  costs <- 27*spend/q+27*fees/q+.4*spend/2
  stopifnot(fit$status=="OK",fit$value$qty==q[which.min(costs)])
}
epq <- inventory_feasible_lot(100,4,2,1,1,80,production_rate=200)
stopifnot(epq$value$qty=="28")
asymmetric <- list(list(qty=2,prob="0.25"),list(qty=6,prob="0.75"),list(qty=100,prob=0))
left <- inventory_newsvendor(asymmetric,0,2,detail=TRUE)
right <- inventory_newsvendor(asymmetric,1,0,detail=TRUE)
left_grid <- inventory_newsvendor(asymmetric,0,2,c(4,3),TRUE)
right_grid <- inventory_newsvendor(asymmetric,1,0,c(9,7),TRUE)
stopifnot(left$value$qty=="0",left$value$expected_shortage=="5",left$value$expected_excess=="0",
          right$value$qty=="6",right$value$expected_excess=="1",right$value$expected_cost=="0",
          left_grid$value$qty=="3",left_grid$value$expected_shortage=="2.25",left_grid$value$expected_excess=="0.25",
          right_grid$value$qty=="7",right_grid$value$expected_excess=="2",
          inventory_newsvendor(asymmetric,0,0)$status=="ERROR")
