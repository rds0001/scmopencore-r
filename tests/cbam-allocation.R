library(scmopencore)
tx <- list(import_year=2026,quantity="10",unit="T",good=list(
    id="C",commodity_code="25232900",known_from="2026-09-10",
    mode="default",verified=TRUE,country_table="Albania"))
args <- list(quantity="10",specific_emissions=NULL,free_allocation=tx,in_scope=TRUE,
             evidence_complete=TRUE,credits=list(),annual_reference_price=NULL,
             import_year=2026,known_at="2026-12-07")
result <- do.call(trade_cbam,args)
stopifnot(result$status=="OK",result$value$gross_certificates=="10.23",
          result$value$free_allocation=="6.4935",result$value$net_certificates=="3.7365")
args$specific_emissions <- "1"
stopifnot(do.call(trade_cbam,args)$value$code=="DEFAULT_INTENSITY_MISMATCH")
args$quantity <- "20"
stopifnot(do.call(trade_cbam,args)$value$code=="IMPORT_ENTRY_MISMATCH")
