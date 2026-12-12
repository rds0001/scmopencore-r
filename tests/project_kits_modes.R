library(scmopencore)
kit <- list(requirements=list(old=1,unused=0),opening=list(old=1,new=2),horizon_day=3,
            receipts=list(list(id="in",day=2,material="adapter",qty=1)),prerequisites=list(drawing=1),
            site_windows=list(list(start=0,end=4)),kits=list(list(id="North"),list(id="South")),
            allocations=list(list(id="lock",day=2,material="old",qty=1,kit_id="South")))
sub <- list(id="approved",kit_id="North",required="old",provided="new",units_per_required=2,
            extras=list(adapter=1),qualified=TRUE,valid_from=1,valid_to=3)
options <- function(rule) do.call(project_kit_ready,c(kit,list(substitutions=list(rule))))
p <- options(sub)
stopifnot(p$value$complete_kits==2,p$value$sum_ready_days==4,
          p$value$assignments$South$reserved_used$old=="1",p$value$assignments$North$materials$new=="2",
          p$value$remaining_free$adapter=="0")
sub$valid_to <- 2
stopifnot(options(sub)$value$complete_kits==1)
sub$valid_to <- 3
sub["qualified"] <- list(NULL)
u <- options(sub)
stopifnot(u$status=="UNDETERMINED",u$value$qualified_plan$complete_kits==1)
hom <- list(requirements=list(A=2,adapter=0),opening=list(A=4),receipts=list(),prerequisites=list(sign=1),
            site_windows=list(list(start=0,end=2)),horizon_day=1)
result <- do.call(project_kit_ready,c(hom,list(zero_policy="ignore",detail=TRUE)))
stopifnot(do.call(project_kit_ready,hom)$status=="ERROR", result$value$earliest_ready==1,
          result$value$series[[1]]$limiting_materials[[1]]=="A",result$value$series[[2]]$ready_kits==2)
job <- function(id) list(id=id,ready_day=0,predecessors=list(),modes=list(
  list(id="fast",duration=1,cost="12.5",loads=list(team=1,tool=1),skill_requirements=list(team=list("HV"))),
  list(id="slow",duration=3,cost=4,loads=list(tool=1))))
tasks <- list(job("A"),job("B")); cap <- list(team=rep(1,6),tool=rep(1,6)); skilled <- list(team=list("HV"))
rapid <- project_resource_schedule(tasks,cap,skills=skilled,objective="finish_then_cost")
cheap <- project_resource_schedule(tasks,cap,skills=skilled,objective="cost_then_finish")
stopifnot(rapid$value$total_cost=="25",rapid$value$finish_day==2,cheap$value$total_cost=="8",
          cheap$value$finish_day==6,length(cheap$value$tight_resources)==6)
tasks[[1]]$latest_finish <- 1
limited <- project_resource_schedule(tasks,cap,skills=skilled,objective="cost_then_finish")
stopifnot(limited$value$total_cost=="16.5",limited$value$finish_day==4,
          project_resource_schedule(tasks,cap,skills=list(team=list()))$status=="INFEASIBLE",
          project_resource_schedule(tasks,cap,skills=list())$status=="UNDETERMINED")
