library(scmopencore)
cases <- jsonlite::fromJSON("workflow_cases.json", simplifyVector=FALSE)
compare_fields <- function(observed, expected, path) {
    if (!is.list(expected)) {
        if (!isTRUE(all.equal(observed,expected,tolerance=1e-10,check.attributes=FALSE)))
            stop(path, " differs: ", deparse(observed), " / ", deparse(expected))
    } else if (is.null(names(expected))) {
        stopifnot(is.list(observed), length(observed)==length(expected))
        for (i in seq_along(expected)) compare_fields(observed[[i]],expected[[i]],paste0(path,"[",i,"]"))
    } else {
        for (key in names(expected)) {
            if (!(key %in% names(observed))) stop(path, " lacks ", key)
            compare_fields(observed[[key]],expected[[key]],paste(path,key,sep="."))
        }
    }
}
for (case in cases) {
    fun <- getExportedValue("scmopencore",sub("^workflow[.]","",case$method_id))
    result <- fun(case$input)
    serialized <- jsonlite::toJSON(result,auto_unbox=TRUE,null="null",digits=NA)
    compare_fields(jsonlite::fromJSON(serialized,simplifyVector=FALSE),case$expected,case$id)
}

w12 <- Filter(function(case) startsWith(case$id,"W12"),cases)[[1L]]$input
fast <- Filter(function(option) option$id=="FAST",w12$alternatives)[[1L]]
fast$footprint$functional_units <- 2
w12$alternatives <- list(fast)
comparison <- compare_customer_solutions(w12)
stopifnot(comparison$points$FAST$kg_co2e=="2.5",comparison$status=="OK")
w12$alternatives[[1L]]$footprint$required_segments <- c(fast$footprint$required_segments,"missing")
partial <- compare_customer_solutions(w12)
stopifnot(partial$status=="UNDETERMINED",partial$points$FAST$status=="PARTIAL",
          is.null(partial$points$FAST$kg_co2e),
          identical(partial$points$FAST$finish_day,comparison$points$FAST$finish_day),
          identical(partial$points$FAST$tco,comparison$points$FAST$tco))

w13 <- jsonlite::fromJSON(system.file("extdata","invoice_negotiation.json",package="scmopencore"),
                          simplifyVector=FALSE)
settlement <- reconcile_project_invoice(w13)
review <- settlement$commercial_review
stopifnot(settlement$cash_posted=="36", review$negotiation$proposal=="10",
          review$contribution$delta=="6", review$proposal_cash$closing=="10",
          review$scheduled_cash$closing=="4")
w13$match$previously_invoiced_qty <- 7
held <- reconcile_project_invoice(w13)$commercial_review
stopifnot(held$standalone_match=="MATCHED", held$negotiation$action=="NO_ACTION",
          !"proposal_cash" %in% names(held))
