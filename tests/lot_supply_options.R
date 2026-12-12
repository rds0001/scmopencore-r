library(scmopencore)

# Two delayed units of A and an outsourced B use the available end-period capacity.
job <- list(demand=list(A=c(2,0),B=c(0,2)),capacity=c(0,1),setup_cost=0,
            unit_cost=2,holding_cost=1,
            outsourcing=list(capacity=list(A=c(0,0),B=c(1,0)),unit_cost=3,lead_time=1),
            overtime=list(capacity=c(0,2),unit_cost=2),
            backlog=list(limit=list(A=c(2,0),B=c(0,0)),unit_cost=1))
tree <- list(demand=list(P=c(0,2)),capacity=c(0,2),setup_cost=0,unit_cost=9,holding_cost=0,
             outsourcing=list(capacity=c(2,0),unit_cost=1,lead_time=1),
             scenarios=list(list(id="H",weight="0.5"),list(id="L",weight="0.5",demand=list(P=c(0,1)))),
             information_sets=list(H=c("root","H"),L=c("root","L")))
kit <- list(demand=list(KIT=1L,PART=0L),capacity=1L,setup_cost=0,unit_cost=2,holding_cost=0,
            component_requirements=list(KIT=list(PART=2L)),setup_families=list(KIT="F"),
            family_setup_cost=3,family_setup_load=1L,
            outsourcing=list(capacity=list(KIT=0L,PART=2L),unit_cost="1.25"),
            overtime=list(capacity=1L,unit_cost="0.5"))
for (search in list(NULL,list(node_limit=1000))) {
  run <- function(args) do.call(planning_capacitated_lot,c(args,list(search=search)))
  r <- run(job)
  v <- r$value
  stopifnot(r$status=="OK",v$total_cost=="15",all(unlist(v$ending_backlog$A)==c(2,0)),
            all(unlist(v$outsourced_orders$B)==c(1,0)),all(unlist(v$outsourced_receipts$B)==c(0,1)),
            all(unlist(v$overtime_used)==c(0,2)),v$cost_breakdown$backlog=="2",
            v$cost_breakdown$outsourcing=="3",v$cost_breakdown$overtime=="4")
  r <- run(tree)
  stopifnot(r$status=="OK",r$value$expected_cost=="5.5",r$value$purchase_policy[["0"]]$root$P==1,
            r$value$scenarios$L$total_cost=="1",all(unlist(r$value$scenarios$H$production$P)==c(0,1)))
  r <- run(kit)
  stopifnot(r$status=="OK",r$value$total_cost=="8",r$value$component_consumption$PART[[1]]==2,
            r$value$family_setup_cost=="3",r$value$overtime_used[[1]]==1)
}
r <- do.call(planning_capacitated_lot,c(tree,list(search=list(node_limit=0))))
stopifnot(r$status=="NOT_SOLVED")
r <- planning_capacitated_lot(1,0,0,1,0,outsourcing=list(capacity=10,lead_time=1,unit_cost=0),
                              backlog=list(limit=1,unit_cost=0))
stopifnot(r$status=="INFEASIBLE")
stopifnot(planning_capacitated_lot(1,0,0,1,0,backlog=list(limit=2))$status=="ERROR")
