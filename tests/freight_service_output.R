library(scmopencore)
fixture <- jsonlite::read_json(system.file("extdata","freight_service_output.json",package="scmopencore"),
                              simplifyVector=FALSE)
x <- fixture$freight_transport
r <- do.call(emissions_transport_chain,x)
stopifnot(r$status=="OK",r$value$service_total_kg_co2e=="64",r$value$activity_quantity=="250",
          r$value$intensity=="0.256",r$value$evidence$leg1$factor_source=="registry-leg1")
x$elements[[2]]$evidence$known_from <- "2030-12-03"
r <- do.call(emissions_transport_chain,x)
stopifnot(r$status=="UNDETERMINED",is.null(r$value$intensity),r$value$known_kg_wtw=="52")
x$reporting$as_of <- "2030-12-01"
stopifnot(do.call(emissions_transport_chain,x)$status=="NOT_APPLICABLE")
x <- fixture$freight_hub
r <- do.call(emissions_transport_chain,x)
stopifnot(r$value$service_total_kg_co2e=="5",r$value$activity_quantity=="8",r$value$intensity=="0.625",
          r$value$intensity_unit=="kgCO2e/t")
x$elements[[2]]$shipment_t <- 4
stopifnot(do.call(emissions_transport_chain,x)$value$code=="HUB_THROUGHPUT_CONFLICT")
