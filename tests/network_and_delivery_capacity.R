library(scmopencore)
file <- system.file("extdata","finite_capacity_cases.json",package="scmopencore",mustWork=TRUE)
x <- jsonlite::fromJSON(file,simplifyVector=FALSE)
p <- do.call(allocation_optimize,x$split)$value
stopifnot(identical(p$selected,list("K")),p$completion$K$previously_delivered$P=="2")
x$split$supply$P <- 0
stopifnot(!do.call(allocation_optimize,x$split)$value$completion$K$complete)
z <- do.call(allocation_repromise,x$otif)$value$otif
stopifnot(z$original$failed==1,z$revised$rate_fraction$numerator==1,z$revised$rate_fraction$denominator==1)
z <- do.call(network_facility_location,x$relocation)$value
stopifnot(z$periods[[2]]$asset_use$LINE$OLD==2,z$periods[[2]]$asset_use$LINE$NEW==2)
x$relocation$demand$X[[2]] <- 3
stopifnot(do.call(network_facility_location,x$relocation)$status=="INFEASIBLE")
z <- do.call(network_transport_plan,x$express)$value
stopifnot(z$departures$EA==1,z$departures$RB==1,z$departures$EB==0,z$total_cost=="5")
p <- do.call(network_vehicle_routes,x$routes)
stopifnot(p$value$route_trace$T$visits[[2]]$volume=="6")
x$routes$vehicles[[1]]$volume_capacity <- 5
for(method in c("exact","insertion")) {
  x$routes$method <- method;p <- do.call(network_vehicle_routes,x$routes)
  stopifnot(p$status==if(method=="exact") "INFEASIBLE" else "NOT_SOLVED",!p$value$complete,
            identical(sort(unlist(c(p$value$unassigned,p$value$partial_routes$T),use.names=FALSE)),c("A","B","C","D")))
}
