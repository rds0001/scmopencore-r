library(scmopencore)
guide <- readLines(system.file("guide","PRODUCT_PASSPORTS.md",package="scmopencore"),warn=FALSE)
cases <- lapply(which(guide=="```json"),function(start) {
    end <- min(which(seq_along(guide)>start & guide=="```"))
    jsonlite::fromJSON(paste(guide[seq.int(start+1L,end-1L)],collapse="\n"),simplifyVector=FALSE)
})
check <- function(x,status,reason=NULL) {
    r <- do.call(trade_product_restrictions,x)
    stopifnot(identical(r$status,status))
    if(!is.null(reason)) stopifnot(reason %in% unlist(c(r$value$failed,r$value$missing)))
    r$value
}
x <- cases[[1]]
invisible(check(x,"PASS"))
x$profile$acts[[1]]$effect <- "exemption"
invisible(check(x,"UNDETERMINED","delegated_exemption_basis"))
x$profile$acts[[1]]$exemption_basis <- "equivalent_union_system"
invisible(check(x,"NOT_APPLICABLE"))
x <- cases[[1]]
x$as_of <- x$known_at <- "2027-02-19"
x$profile$calendar <- list(source="Holiday ledger",valid_from="2027-01-01",known_from="2027-01-01",holidays=list("2027-02-12"))
x$transaction$copy_requests <- list(list(id="dealer",received_on="2027-02-11",provided_on="2027-02-19",free=TRUE,prompt=TRUE))
invisible(check(x,"PASS"))
x$transaction$copy_requests[[1]]$provided_on <- NULL
x$transaction$copy_requests[[1]]$open <- TRUE
invisible(check(x,"BLOCK","dealer.five_working_days"))
x$as_of <- x$known_at <- "2027-02-18"
stopifnot(identical(check(x,"PASS")$pending_requests,list("dealer")))
x <- cases[[2]]
invisible(check(x,"PASS"))
x$transaction$passport$previous_ids <- list("original-2")
invisible(check(x,"BLOCK","original_passport_links"))
x <- cases[[2]]
x$transaction$battery$capacity <- "2.0000000000000000000000"
invisible(check(x,"NOT_APPLICABLE"))
x$transaction$battery$capacity <- "2.0000000000000000000001"
invisible(check(x,"PASS"))
x$transaction$passport$fields[["3"]]$access <- "public"
invisible(check(x,"BLOCK","field.3.access"))
x <- cases[[2]]
x$as_of <- x$known_at <- "2028-04-03"
x$transaction$event <- "waste"
x$transaction$battery$original_market_date <- "2027-02-18"
x$transaction$battery$waste_responsibility_role <- "selected_waste_operator"
x$transaction$battery$waste_responsible_id <- "recycler"
fact <- function(k) list(id=k,subject_id=x$transaction$product_id,value=TRUE,valid_from="2028-04-03",known_from="2028-04-03")
x$transaction$facts$waste_responsibility <- fact("appointment")
x$transaction$passport$fields[["4c"]]$value <- "waste"
invisible(check(x,"BLOCK","responsible_operator"))
x$transaction$passport$responsible_operator_id <- "recycler"
invisible(check(x,"PASS"))
x$transaction$event <- "recycled"
x$transaction$retired_passport_id <- x$transaction$passport$id
x$transaction$facts$recycling_completed <- fact("completion")
x$transaction$facts$passport_ceased <- fact("closure")
invisible(check(x,"BLOCK","passport_ceased"))
x$transaction$passport <- NULL
invisible(check(x,"PASS"))

x <- cases[[2]]
x$transaction$battery$design <- list(purpose="traction",vehicle_class="L",weight_kg="25.000000",sealed=TRUE)
invisible(check(x,"UNDETERMINED","consistent_battery_design_classification"))
x$transaction$battery$category <- NULL
invisible(check(x,"PASS"))
x$transaction$battery$design$weight_kg <- "25.0000000000000001"
invisible(check(x,"UNDETERMINED","field.1k"))
