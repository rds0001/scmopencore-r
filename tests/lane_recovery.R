library(scmopencore)
w <- list(profile="lane_network",resources=list(PORT=c(3),PICK=c(3)),
  lanes=list(list(id="A",resources=c("PORT","PICK"),capacity=c(2),lead_time=0L),
             list(id="B",resources=c("PORT","PICK"),capacity=c(1),lead_time=0L)),
  orders=list(list(id="P",qty=3L,release_day=0L,due_day=0L,lanes=c("A","B"),
                   partial_acceptance=TRUE,late_unit_day_cost="2",unmet_unit_cost="10")),
  disruption=list(resource="PORT",start_day=0L,available_fraction="0"),
  options=list(list(id="STAFF",qualified=TRUE,extra_capacity=list(PORT=c(3)),cost="2"),
               list(id="SPLIT",qualified=TRUE,split_orders="P",cost="1")))
x <- resilience_recovery_plan(w)
stopifnot(x$status=="OK",identical(unlist(x$value$best_actions),c("SPLIT","STAFF")),x$value$improvement=="27",
          identical(vapply(x$value$alternatives,"[[","","total_cost"),c("30","31","32","3")))
p <- x$value$plan
stopifnot(sum(vapply(p$shipments,"[[",0.0,"qty"))==3,unlist(p$lane_used$A)==2,
          unlist(p$resource_used$PORT)==3,unlist(p$resource_used$PICK)==3)
for (gate in list(FALSE,NULL)) {
  v <- w
  v$orders[[1L]]["partial_acceptance"] <- list(gate)
  a <- resilience_recovery_plan(v)$value
  stopifnot(length(a$best_actions)==0L,tail(a$alternatives,1)[[1L]]$status==if(is.null(gate)) "UNDETERMINED" else "INELIGIBLE")
}
v <- w
v$options <- lapply(v$options,function(o) {o$exclusive_group <- "emergency";o})
stopifnot(resilience_recovery_plan(v)$value$alternatives[[4L]]$status=="INELIGIBLE")
v <- w
v$resources <- list(PORT=c(3,3,3))
v$lanes <- list(list(id="A",resources="PORT",capacity=c(3,3,3),lead_time=1L))
v$orders[[1L]]$lanes <- "A"
v$orders[[1L]]$due_day <- 1L
v$orders[[2L]] <- utils::modifyList(v$orders[[1L]],list(id="LATE",qty=2,release_day=1,due_day=2))
d <- list(resource="PORT",start_day=1L,known_day=2L,available_fraction=c("0.5","0"))
v$known_at <- 1L
stopifnot(resilience_disruption_impact(v,d)$value$penalty_increase=="0")
v$known_at <- 2L
x <- resilience_disruption_impact(v,d)$value$disrupted
stopifnot(all(unlist(x$resource_capacity$PORT)==c(3,1,0)),x$orders$P$finish_day==1L,x$orders$LATE$unmet==2L)
w$disruption$known_day <- 1L
stopifnot(resilience_recovery_plan(w)$status=="ERROR")
