library(scmopencore)
sys.source(system.file("examples","regional_dispatch.R",package="scmopencore",mustWork=TRUE),envir=environment())
world$shipments <- world$shipments[1:2]
world$lanes[[1L]]$capacity_kg <- 2
world$lanes[[1L]]$cost_eur_per_trip <- 4
cheap <- world$lanes[[1L]]
cheap$id <- "second"
cheap$cost_eur_per_trip <- 3
world$lanes[[3L]] <- cheap
x <- compare_supply_networks(list(dispatch=world))
stopifnot(x$status=="OK",x$on_time==2L,x$transport_cost=="7",identical(x$assignments,list("job-A"="second","job-B"="van")))
world$stock[[1L]]$qty <- 1
world$shipments[[1L]]$due <- 0L
world$shipments[[2L]]$release <- 2L
world$shipments[[2L]]$due <- 3L
x <- compare_supply_networks(list(dispatch=world))
stopifnot(x$status=="OK",x$on_time==1L,x$delivered_shipments==1L,x$stock_constraints_retained==1L,
          x$assignments[["job-B"]]=="second")
world$shipments <- world$shipments[1L]
world$lanes <- world$lanes[1L]
world$materials[[1L]]$mass_kg <- world$materials[[1L]]$volume_l <- world$shipments[[1L]]$qty <- "0.0001"
world$lanes[[1L]]$capacity_kg <- world$lanes[[1L]]$capacity_l <- world$lanes[[1L]]$cost_eur_per_trip <- "0.00000001"
x <- compare_supply_networks(list(dispatch=world))
stopifnot(x$status=="OK",x$transport_cost=="0.00000001")
world$lanes[[1L]]$capacity_l <- 0
stopifnot(compare_supply_networks(list(dispatch=world))$delivered_shipments==0L)
world$stock[[2L]] <- world$stock[[1L]]
stopifnot(compare_supply_networks(list(dispatch=world))$code=="ERR_DUPLICATE_STOCK")

small <- list(id="small",zone="site",warehouse="depot",capacity_kg=2,capacity_l=2,
              cost_eur_per_trip="8.5",transit_days=1L,distance_km=8)
large <- utils::modifyList(small,list(id="large",capacity_kg=3,capacity_l=3,cost_eur_per_trip=11,distance_km=2))
three <- list(materials=list(list(id="M",mass_kg=1,volume_l=1)),
              stock=list(list(warehouse="depot",material="M",qty=3)),lanes=list(small,large),
              shipments=lapply(letters[1:3],function(id) list(id=id,zone="site",material="M",qty=1,release=0L,due=1L)))
x <- compare_supply_networks(list(dispatch=three,compare_rules=TRUE))
stopifnot(x$transport_cost=="11",x$baselines$cheapest_lane$transport_cost=="19.5",
          x$baselines$nearest_warehouse$transport_cost=="11")
