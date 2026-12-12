library(scmopencore)

# Compare the same pallet on two routes. All vehicle factors are illustrative.
pallet <- list(id="pallet",origin="plant",destination="site",net_goods_kg=200,packaging_kg=50)
factor_record <- function(id, value) {
    list(id=id,value=value,unit="kgCO2e/vehicle-km",version="example-1",quality="synthetic")
}
offer <- function(id, loaded, empty, loaded_rate, empty_rate=NULL) {
    leg <- list(id="outbound",origin="plant",destination="site",shipment_ids=list("pallet"),
                loaded_km=loaded,empty_km=empty,vehicle_gross_kg=8100,vehicle_tare_kg=7100,
                loaded_factor=factor_record(paste0("loaded-",id),loaded_rate))
    if (empty > 0) leg$empty_factor <- factor_record(paste0("return-",id),empty_rate)
    list(id=id,boundary="WTW",gwp_basis="example-GWP100",legs=list(leg))
}
services <- list(offer("shared",180,60,"0.8","0.6"),offer("alternative",200,0,"0.65"))
out <- emissions_transport(shipments=list(pallet),services=services,baseline="shared")
stopifnot(out$status=="OK")
base <- out$value$services$shared
stopifnot(base$kg_co2e=="180",base$allocated_kg_co2e=="45",base$unallocated_kg_co2e=="135")
print(out$value$comparisons$alternative)
