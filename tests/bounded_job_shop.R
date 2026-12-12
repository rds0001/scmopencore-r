library(scmopencore)
operations <- list(list(id="assembly",family="B",ready_day=0,predecessors=list(),fixed_start=1,
  modes=list(list(id="slow",machine="M",duration=3,loads=list(M=1)),
             list(id="swift",machine="M",duration=1,loads=list(M=1)))))
capacity <- list(M=rep(1,5))
setup <- list(machines=list(M=list(initial_family="A",transitions=list(A=list(B=1)))))
for(spec in list(NULL,setup)) {
  r <- schedule_job_shop(operations,capacity,spec,list(node_limit=2))
  stopifnot(r$status=="FEASIBLE",!r$value$optimal,r$value$finish_day==4,r$value$lower_bound==2)
  if(length(spec)) stopifnot(r$value$schedule$assembly$setup_start==0)
  stopifnot(schedule_job_shop(operations,capacity,spec,list(node_limit=0))$status=="NOT_SOLVED",
            schedule_job_shop(operations,capacity,spec,list(node_limit=20))$value$finish_day==2)
}
many <- lapply(1:12,function(i) list(id=paste0("J",i),ready_day=0,predecessors=list(),
                                    modes=list(list(id="run",duration=1,loads=list(M=1)))))
limited <- schedule_job_shop(many,list(M=rep(1,20)),search=list(time_limit_seconds="0.000000001"))
stopifnot(limited$status %in% c("NOT_SOLVED","FEASIBLE"),limited$value$termination=="TIME_LIMIT",
          !limited$value$optimal)
