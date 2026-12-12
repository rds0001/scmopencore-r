library(scmopencore)
j <- list(id="swap", location="plant", earliest=0L, latest=4L, sla_finish=5L, duration=2L,
          skills=list(), spares_required=list(fuse=2L), crew_size=2L, shutdown=c(2L,4L),
          roles=list(list(id="isolate",skills="electric"),list(id="witness",skills="test")))
p <- function(id, skill) list(id=id,depot="base",shift_start=0L,shift_end=6L,skills=skill,spares=list(fuse=1L))
teams <- list(p("A","electric"),p("B","test"))
travel <- list(base=list(base=0L,plant=1L),plant=list(base=1L,plant=0L))
result <- service_dispatch(list(j),teams,travel,travel)
stopifnot(result$status=="OK",result$value$return_days$A==5,result$value$distance=="4",
          result$value$sla_slack$swap==1,result$value$technician_time$A$waiting==1,
          result$value$technician_time$B$elapsed==5,result$value$role_assignments$swap$witness=="B")
j$required_evidence <- "permit"
cfg <- list(jobs=list(j),teams=teams,travel_time=travel,distance=travel,evidence=list(permit=TRUE),unit_travel_cost="2.5")
fit <- plan_field_service(cfg)
stopifnot(fit$status=="OK",fit$travel_cost=="10",fit$start_days$swap==2)
cfg$evidence$permit <- FALSE
stopifnot(plan_field_service(cfg)$status=="BLOCK")
teams[[1L]]$shift_end <- 4L
stopifnot(service_dispatch(list(j),teams,travel,travel)$status=="INFEASIBLE")
teams <- list(p("A",c("electric","test")),p("B",character()))
stopifnot(service_dispatch(list(j),teams,travel,travel)$status=="INFEASIBLE")
j$duration <- 0L
stopifnot(service_dispatch(list(j),teams,travel,travel)$status=="ERROR")
