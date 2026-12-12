library(scmopencore)
u <- list(family="uniform",low=2,high=10)
result <- inventory_newsvendor(u,3,1,detail=TRUE)
stopifnot(result$units$qty=="demand_unit",result$units$expected_cost=="currency",length(result$limits)>0)
v <- result$value
stopifnot(v$qty=="8",v$expected_shortage=="0.25",v$expected_excess=="2.25",v$expected_cost=="3",
          v$cycle_service_probability=="0.75", abs(as.numeric(v$fill_rate)-23/24)<1e-14,
          v$expected_shortage_cost=="0.75",v$expected_excess_cost=="2.25")
v <- inventory_newsvendor(list(family="uniform",low=0,high=10),1,1,c(6,4),TRUE)$value
stopifnot(v$qty=="4",v$expected_cost=="2.6",v$cycle_service_probability=="0.4",v$fill_rate=="0.64")
bins <- list(family="piecewise_uniform",intervals=list(list(low=4,high=8,prob="0.75"),
              list(low=0,high=2,prob="0.25"),list(low=80,high=100,prob=0)))
v <- inventory_newsvendor(bins,1,3,detail=TRUE)$value
stopifnot(v$qty=="2",v$expected_demand=="4.75",v$expected_shortage=="3",v$expected_excess=="0.25",
          v$expected_cost=="3.75",inventory_newsvendor(bins,1,3,c(4,3))$value$qty=="3",
          inventory_newsvendor(bins,1,0)$value$qty=="8",inventory_newsvendor(bins,0,1)$value$qty=="0",
          inventory_newsvendor(bins,5,3,detail=TRUE)$value$expected_cost=="6.75")
e <- list(family="exponential",mean=4)
v <- inventory_newsvendor(e,3,1,detail=TRUE)$value
q <- 4*log(4)
stopifnot(abs(as.numeric(v$qty)-q)<1e-12,abs(as.numeric(v$expected_cost)-q)<1e-12,
          abs(as.numeric(v$expected_excess)-(q-3))<1e-12,v$expected_shortage=="1",v$fill_rate=="0.75")
v <- inventory_newsvendor(e,3,1,c(7,4),TRUE)$value
stopifnot(v$qty=="7",abs(as.numeric(v$expected_cost)-(3+16*exp(-1.75)))<1e-12)
v <- inventory_newsvendor(e,1,0)
stopifnot(v$status=="NOT_ATTAINED",v$value$code=="NO_FINITE_OPTIMUM",is.null(v$value$qty),
          inventory_newsvendor(e,1,0,c(2,7))$value$qty=="7")
v <- inventory_newsvendor(e,1,1,"0.00000004",TRUE)$value
stopifnot(abs(as.numeric(v$expected_excess)/2e-16-1)<1e-8)
for (bad in list(list(family="normal",mean=1),list(family="uniform",low=-1,high=1),list(family="uniform",low=2,high=2),
                 list(family="exponential",mean=0),list(family="piecewise_uniform",intervals=list()),
                 list(family="piecewise_uniform",intervals=list(list(low=0,high=2,prob="0.5"),list(low=1,high=3,prob="0.5")))))
  stopifnot(inventory_newsvendor(bad,1,1)$status=="ERROR")
# A named R list of old-style demand records is still a finite distribution.
stopifnot(inventory_newsvendor(list(batch=list(qty=2,prob=1)),2,1)$value$qty=="2")
