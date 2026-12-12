library(scmopencore)

# Three service shipments fit one larger truck. Two would fit one smaller van.
shipments <- lapply(c("job-A","job-B","job-C"),function(k)
    list(id=k,zone="site",material="part",qty=1,release=0L,due=1L))
lane <- function(id,kg,litres,price) list(id=id,warehouse="depot",zone="site",capacity_kg=kg,
                                          capacity_l=litres,cost_eur_per_trip=price,transit_days=1L)
world <- list(materials=list(list(id="part",mass_kg=2,volume_l=3)),
              stock=list(list(warehouse="depot",material="part",qty=3)),shipments=shipments,
              lanes=list(lane("van",4,6,"8.5"),lane("truck",8,12,11)))
plan <- compare_supply_networks(list(dispatch=world))
stopifnot(plan$status=="OK",plan$on_time==3L,plan$transport_cost=="11",length(plan$trips)==1L)
print(plan$trips)
