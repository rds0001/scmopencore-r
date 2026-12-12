library(scmopencore)
scope <- c(planning.mrp="Finite production resource capacity is not assessed.",
           project.critical_path="Precedence dates assume unlimited renewable resources.",
           schedule.aggregate_plan="Aggregate period capacity does not certify a feasible operation sequence.")
for (id in names(scope)) {
    method <- getExportedValue("scmopencore",sub(".","_",id,fixed=TRUE))
    result <- do.call(method,example_input(id))
    stopifnot(result$status=="OK",scope[[id]] %in% unlist(result$limits))
}
mode <- list(id="bench",duration=1L,loads=list(machine="1"))
make_op <- function(id,before=list()) list(id=id,ready_day=0L,predecessors=before,modes=list(mode))
tasks <- list(make_op("assemble"),make_op("test",list("assemble")))
cap <- list(machine=c(1,1,1))
j <- schedule_job_shop(tasks,cap)
stopifnot(j$value$finish_day == 2, j$value$schedule$assemble$start == 0)
stopifnot(project_resource_schedule(tasks,list(machine=c(1)))$status == "INFEASIBLE")
gates <- list(assemble=TRUE,test=TRUE)
m <- list(assemble=list(board=1))
r <- list(list(id="board1",material="board",qty=1,day=1L))
ctp <- promise_ctp(tasks,cap,m,list(board=0),r,gates)
stopifnot(ctp$value$finish_day == 3, ctp$value$schedule$assemble$start == 1)
gates$test <- FALSE
stopifnot(promise_ctp(tasks,cap,m,list(board=0),r,gates)$status=="BLOCK")
stopifnot(promise_prerequisites(list(all=list("lic","site")),
                 list(list(id="lic",status=TRUE,valid_from=0L,valid_to=2L,known_day=0L)),2L,1L)$status=="BLOCK")
v <- list(id="A",qualified=TRUE,complete=TRUE,equivalent=TRUE,cost=2,finish_day=3L,emissions=1)
stopifnot(promise_compare_variants(list(v))$value$best=="A")
ready <- project_kit_ready(list(a=2),list(a=3),list(),list(site=1L),list(list(start=0L,end=2L)),2L)
stopifnot(ready$value$earliest_ready==1L,ready$value$series[[3L]]$ready_kits==0)
jobs <- list(list(id="a",duration=1L,predecessors=list()))
milestones <- list(list(id="sign",requires=list("a"),payment_lag=2L,amount=3))
stopifnot(project_change_milestones(jobs,list(a=4L),milestones)$value$milestones[[1]]$payment_day==6)
policy <- schedule_dispatch(list(list(id="x",duration=2L,due_day=1L,ready_day=0L)),c(0L,2L,3L))
stopifnot(policy$value$schedule[[1L]]$start==2L)
bind <- schedule_execution_bindings(list(list(id="s",actual_start=0L,planned_work=4L,completed_work=2L,
     preemptible=FALSE,resource="bench",consumed_material=list(a=1))),2L)
stopifnot(bind$value$bindings[[1L]]$finish==4)
agg <- schedule_aggregate_plan(c(0,4),list(reg=c(2,2)),list(reg=1),1,10)
stopifnot(agg$value$total_cost==6,identical(agg$value$production$reg,list(2,2)))
a <- allocation_ration(5L,list(a=4L,b=2L),policy="max_min")
stopifnot(a$value$allocated$a==3,a$value$allocated$b==2)
orders <- list(list(id="A",tier=1L,mandatory=FALSE,requirements=list(m=2),margin=4))
gain <- allocation_capacity_value(list(m=1),orders,list(list(id="gain",additional_capacity=list(m=1),cost=1)))
stopifnot(gain$value$changes[[1]]$net_margin_change=="3")
stopifnot(allocation_repromise(list(m=1),orders,list("A"),list("A"))$status=="INFEASIBLE")

jobs <- list(list(id="a",predecessors=list(),duration=2L),list(id="b",predecessors=list(),duration=2L),
             list(id="end",predecessors=c("a","b"),duration=1L))
detail <- project_critical_path(jobs, deadline=2L)$value
stopifnot(identical(detail$critical_paths,list(list("a","end"),list("b","end"))),
          detail$slack$a==0,detail$deadline_slack$end == -1)
orders <- lapply(sprintf("job%02d",1:20),function(id) list(id=id,tier=2L,requirements=list(seat=1),margin=1,mandatory=FALSE))
large <- allocation_optimize(list(seat=9),orders,model_instance=TRUE)
stopifnot(large$status=="OK",identical(large$value$selected,as.list(sprintf("job%02d",1:9))),
          large$value$model_instance$schema_version==1L,length(large$value$model_instance$variables)==20L)
shifts <- list(bench=list(list(start=0,finish=1,capacity=1),list(start=1,finish=2,capacity=2)))
bookings <- list(list(id="A",start=0,duration=1,loads=list(bench=1)),
                 list(id="B",start="0.75",duration=1,loads=list(bench=1),predecessors=list("A"),fixed_start=1))
violation <- schedule_capacity_check(shifts,bookings)
stopifnot(violation$status=="VIOLATION",length(violation$value$violations)==3L,
          violation$value$violations[[3L]]$start=="0.75",violation$value$violations[[3L]]$finish=="1")
owned <- sourcing_concentration(list(A=6,B=4),list(A="G",B="G"),
                                list(A=list(X=.5,Y=.5),B=list(Y=1)))
stopifnot(owned$value$hhi=="0.52",owned$value$owner$hhi=="1",owned$value$upstream$hhi=="0.58",
          sourcing_concentration(list(A=0))$status=="UNDETERMINED")
bulk_lanes <- lapply(seq_len(7L),function(i) list(id=paste0("lane",i),multiple=1L,minimum_order=2L,
                            capacity=10L,qualified=TRUE,fixed_cost=1,unit_cost=i))
yields <- stats::setNames(rep(1,7L),paste0("lane",seq_len(7L)))
purch <- sourcing_allocate(12L,bulk_lanes,list(list(id="normal",weight=1,delivered_fraction=yields)),20)
stopifnot(purch$status=="OK",purch$value$orders$lane1==10L,purch$value$orders$lane2==2L,
          purch$value$total_cost=="16")

# A skill without a resource key cannot establish eligibility.
bad_job <- list(id="J",start=0,duration=1,loads=list(M=1),required_skills=list("EL"))
stopifnot(schedule_capacity_check(list(M=1),list(bad_job),list(M=list()))$status=="ERROR")
