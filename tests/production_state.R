library(scmopencore)
move <- list(id="transfer",planned_work=5,completed_work=2,actual_start=0,preemptible=TRUE,resource="van",
             kind="travel",arrival_day=6,consumed_material=list(core="3"),
             cancellation=list(day=1,known_day=2,authorized=TRUE,cost="7.5",scrap_qty=list(core=1)))
now <- schedule_execution_bindings(list(move),2,2)$value
stopifnot(now$bindings[[1L]]$finish==6,now$cancellation_cost=="7.5",now$consumed_material$core=="3",
          !length(schedule_execution_bindings(list(move),2,1)$value$cancellations))
change <- list(id="survey",operation="transfer",effective_day=2,known_day=3,changes=list(arrival_day=7))
copy <- change;copy$id <- "duplicate"
stopifnot(schedule_execution_bindings(list(move),2,3,list(change))$value$bindings[[1L]]$finish==7,
          schedule_execution_bindings(list(move),2,3,list(change,copy))$status=="ERROR")
cfg <- list(resource="cell",as_of=0,opening=list(kit=0),receipts=list(list(id="in",day=1,material="kit",qty=1)),
            bindings=list(list(id="fixed",resource="cell",start=2,finish=3)))
rows <- lapply(c("cut","fixed"),function(id) list(id=id,ready_day=0,due_day=0,duration=1,materials=list(kit=1)))
res <- schedule_dispatch(rows,c(0,2,3),"edd",cfg)$value
stopifnot(length(res$schedule)==1L,res$schedule[[1L]]$id=="cut",res$schedule[[1L]]$start==3,
          res$withdrawals[[1L]]$day==3,res$ending_inventory$kit=="0")
setup <- list(machines=list(cell=list(initial_family="A",transitions=list(A=list(B=2)))))
jobs <- list(list(id="job",family="B",ready_day=0,predecessors=list(),
                  modes=list(list(id="cut",machine="cell",duration=1,loads=list(cell=1),setup_loads=list(fitter=1)))))
cap <- list(cell=rep(1,5),fitter=c(1,0,1,1,0))
plan <- schedule_job_shop(jobs,cap,setup)
stopifnot(plan$status=="OK",plan$value$schedule$job$setup_start==2,plan$value$finish_day==5)
jobs[[1L]]$fixed_start <- 2
stopifnot(schedule_job_shop(jobs,cap,setup)$status=="INFEASIBLE")
basis <- list(output_unit="pcs",channels=list(regular=list(capacity_unit="h",rate_unit="pcs/h",units_per_capacity=2,qualified=TRUE),
                                               external=list(capacity_unit="h",rate_unit="pcs/h",units_per_capacity=2,qualified=FALSE)))
run <- function() schedule_aggregate_plan(4,list(regular=2,external=10),list(regular=2,external=1),0,20,basis=basis)
res <- run()
stopifnot(res$status=="OK",res$value$total_cost==8,res$value$capacity_used$regular[[1L]]==2)
basis$channels$regular$qualified <- NULL
stopifnot(run()$status=="UNDETERMINED")
basis$channels$regular$rate_unit <- "pcs/min"
stopifnot(run()$status=="ERROR")
