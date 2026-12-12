library(scmopencore)
load_example <- function() jsonlite::fromJSON(system.file("extdata","sourcing_calendar.json",package="scmopencore"),simplifyVector=FALSE)
p <- load_example()
r <- sourcing_allocate(portfolio=p)
stopifnot(r$status=="OK",r$value$total_cost=="7",identical(unlist(r$value$orders$factory),c(3,0,0)),
          identical(unlist(r$value$scenarios$base$items$adapter$served),c("1","0","3")))
p$contracts <- list(list(id="share",lanes=list("local"),share_lanes=list("factory","local"),minimum_share="0.5"))
r <- sourcing_allocate(portfolio=p)
stopifnot(r$value$total_cost=="15",sum(unlist(r$value$orders$factory))==3,sum(unlist(r$value$orders$local))==3)
p <- load_example()
p$lanes <- list(p$lanes[[2L]])
p$lanes[[1L]]$capacity <- 4L
p$requirements$adapter <- c(4,0,0)
p$lanes[[1L]]$quotes <- list(list(id="price",qualified=TRUE,pricing="all_units",
  tiers=list(list(from_qty=1,unit_cost=5),list(from_qty=3,unit_cost=2))),list(id="price",known_day=2))
stopifnot(sourcing_allocate(portfolio=p)$value$total_cost=="8")
p$lanes[[1L]]$quotes[[1L]]$pricing <- "incremental"
stopifnot(sourcing_allocate(portfolio=p)$value$total_cost=="14")
p$lanes[[1L]]$quotes[[1L]]$qualified <- NULL
stopifnot(sourcing_allocate(portfolio=p)$status=="UNDETERMINED")
p <- load_example()
p$service <- "penalized"
p$shortage_cost <- list(adapter=10)
p$scenarios <- list(list(id="normal",weight="0.8",delivered_fraction=list(factory=1,local=1)),
                    list(id="shared",weight="0.2",delivered_fraction=list(factory=0,local=0)))
r <- sourcing_allocate(portfolio=p)
stopifnot(r$value$expected_shortage=="0.8",r$value$total_cost=="15",r$value$full_service_probability=="0.8")
p$max_scenario_shortage <- 3
stopifnot(sourcing_allocate(portfolio=p)$status=="INFEASIBLE")
p <- load_example()
p$requirements$adapter <- c(0,0,0)
p$lanes[[1L]]$contract_minimum <- 3
p$lanes[[1L]]$capacity <- c(0,0,3)
r <- sourcing_allocate(portfolio=p)
stopifnot(r$value$scenarios$base$items$adapter$terminal_transit=="3")
p <- list(requirements=list(part=list(1)),opening=list(part=0),
          lanes=list(list(id="source",item="part",qualified=TRUE,capacity=1,lead_time=0,minimum_order=1,multiple=1,unit_cost=1)),
          service="penalized",shortage_cost=list(part=10),
          scenarios=list(list(id="observed",weight=1,delivered_fraction=list(source=1)),
                         list(id="stress",weight=0,delivered_fraction=list(source=0))))
r <- sourcing_allocate(portfolio=p)
stopifnot(r$value$total_cost=="1",r$value$full_service_probability=="1",r$value$worst_scenario_shortage=="1")
