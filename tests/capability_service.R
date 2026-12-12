library(scmopencore)
s <- service_spares(c(2L,0L,0L),1L,c(1L,1L,1L),1L)
stopifnot(s$value$trace[[1L]]$backlog==1, s$value$trace[[2L]]$served==1,
          s$value$ending_serviceable==1)
job <- list(id="fix",location="x",earliest=0L,latest=3L,duration=1L,sla_finish=2L,
            skills=list("elec"),spares_required=list(fuse=1))
team <- list(id="tech",depot="h",shift_start=0L,shift_end=3L,skills=list("elec"),spares=list(fuse=1))
m <- list(h=list(x=1L,h=0L),x=list(h=1L,x=0L))
f <- service_dispatch(list(job),list(team),m,m)
stopifnot(f$value$finish_days$fix==2L, f$value$distance=="2")
team$spares$fuse <- 0L
stopifnot(service_dispatch(list(job),list(team),m,m)$status=="INFEASIBLE")
item <- list(id="a",owner_ok=TRUE,condition_known=TRUE,qty=4)
route <- list(id="repair",item="a",disposition="repair",qualified=TRUE,capacity=4,yield=.75,unit_value=4,unit_cost=2)
r <- service_return_disposition(list(item),list(route))
stopifnot(r$value$items$a$net_value=="4")
p <- list(id="s",weight=1,demand=c(0L,2L),returns=c(0L,0L))
buy <- service_last_time_buy(list(p),0L,c(0L,1L,2L),2,8,1,0)
stopifnot(buy$value$qty==2,buy$value$expected_cost=="6")
buy <- service_last_time_buy(list(p),0L,c(0L,1L,2L),2,8,1,0,1L)
stopifnot(buy$value$qty==0)
ev <- list(id="build",inputs=list("lot"),outputs=list("serial"),assets=list("site"),day=2L,known_day=3L,complete=FALSE)
stopifnot(identical(service_trace_recall(list(ev),"lot",3L,2L)$value$lots,list("lot")),
          identical(service_trace_recall(list(ev),"lot",3L,3L)$value$coverage_gaps,list("build")))

# A path to an asset uses facts visible at each event and retains serial generation.
trace_event <- function(id,day,inputs,outputs,assets=list(),...) {
  list(id=id,day=day,known_day=day,inputs=inputs,outputs=outputs,
       assets=assets,complete=TRUE,...)
}
serial <- list(id="motor",generation="2")
events <- list(trace_event("via",0L,"bad","middle"),
               trace_event("finish",1L,"middle","branch"),
               trace_event("z",2L,"bad","branch"),
               trace_event("a",2L,"bad","branch"),
               trace_event("paired",3L,c("bad","branch"),"branch",list(serial),
                 lines=list(list(inputs="bad",outputs="branch"),
                            list(inputs="branch",outputs=list(),assets=list(serial)))))
early <- service_trace_recall(events,"bad",3L,2L)$value
explicit <- service_trace_recall(events,"bad",3L,2L,detail=TRUE)$value
tied <- service_trace_recall(events,"bad",3L,3L)$value
simultaneous <- service_trace_recall(events[c(1L,2L,5L)],"bad",3L,3L)$value
stopifnot(!"asset_paths" %in% names(early),identical(explicit$asset_paths,list()),
          identical(tied$asset_paths,list(list(asset=serial,events=list("a","paired")))),
          identical(simultaneous$asset_paths[[1L]]$events,list("via","finish","paired")))
