library(scmopencore)

units <- list(list(id="pack",origin="O",destination="D",net_goods_kg=100,packaging_kg=50),
              list(id="box",origin="M",destination="D",cargo_mass_kg=150))
f <- list(id="drive",unit="kgCO2e/vehicle-km",value=1,version="v1")
first <- list(id="1",origin="O",destination="M",shipment_ids=list("pack"),
              loaded_km=60,empty_km=0,total_cargo_kg=300,loaded_factor=f)
second <- list(id="2",origin="M",destination="D",shipment_ids=list("pack","box"),
               loaded_km=120,empty_km=30,vehicle_gross_kg=1500,vehicle_tare_kg=900,loaded_factor=f,
               empty_factor=list(id="empty",unit="kgCO2e/vehicle-km",value="0.5"))
service <- list(id="service",boundary="WTW",gwp_basis="GWP100",legs=list(first,second))
request <- function(services=list(service)) emissions_transport(shipments=units,services=services,baseline="service")
out <- request()
v <- out$value$services$service
stopifnot(out$status=="OK",v$kg_co2e=="195",v$allocated_kg_co2e=="97.5",v$unallocated_kg_co2e=="97.5",
          v$tonne_km=="90",v$shipment_tonne_km=="45",v$shipments$pack$kg_co2e=="63.75",
          v$shipments$box$kg_co2e=="33.75",v$factors$drive$version=="v1")
gap <- service
gap$id <- "gap"
gap$legs[[1L]]$destination <- "other"
tailpipe <- service
tailpipe$id <- "tailpipe"
tailpipe$boundary <- "TTW"
comp <- request(list(service,gap,tailpipe))
stopifnot(comp$status=="REVIEW",comp$value$excluded$gap=="INCOMPLETE_SERVICE",
          comp$value$excluded$tailpipe=="INCOMPARABLE_FACTOR_BASIS")
for (item in list(list("ERR_CARGO_MASS_BALANCE",list(vehicle_tare_kg=1400)),
                  list("ERR_CARGO_MASS_BASIS",list(total_cargo_kg=600)),
                  list("ERR_DUPLICATE_MOVEMENT",list(movement_id="1")),
                  list("ERR_SHIPMENT_IDS",list(shipment_ids=list("pack","pack"))),
                  list("ERR_MIXED_TRANSPORT_BASIS",list(energy=100)),
                  list("ERR_EMBEDDED_EMPTY_TRAVEL",list(loaded_factor=c(f,list(includes_empty_running=TRUE)))))) {
    broken <- service
    for (k in names(item[[2L]])) broken$legs[[2L]][[k]] <- item[[2L]][[k]]
    stopifnot(request(list(broken))$value$code==item[[1L]])
}
classic <- emissions_transport(100,2,1000,"0.05","illustrative")
stopifnot(classic$status=="OK",classic$value$tonne_km=="200",classic$value$kg_co2e=="10")
