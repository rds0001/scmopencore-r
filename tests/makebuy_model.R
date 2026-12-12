library(scmopencore)
guide <- readLines(system.file("guide","MAKE_OR_BUY.md",package="scmopencore"),warn=FALSE)
start <- match("```json",guide)
end <- min(which(seq_along(guide)>start & guide=="```"))
example <- jsonlite::fromJSON(paste(guide[seq.int(start+1L,end-1L)],collapse="\n"),simplifyVector=FALSE)
legacy <- sourcing_make_or_buy(2L,2L,2L,0,1,0,4)
stopifnot(legacy$status=="OK",legacy$value$make==2,legacy$value$total_cost=="2")
r <- sourcing_make_or_buy(model=example)
s <- r$value$variants$MAKE
stopifnot(r$status=="OK",r$value$best=="MAKE",s$cash_npv==7,s$economic_npv==7,s$peak_funding==9,s$peak_working_capital==4,
          s$investments[["second-cell"]]==0,identical(unname(vapply(s$cashflows,"[[",0.0,"cash")),c(-5,-4,5,11)),
          r$value$sensitivities[["lower-demand"]]$economic_npv==6)
m <- example
m$sunk_costs[[1]]$amount <- 5000
stopifnot(identical(sourcing_make_or_buy(model=m)$value$variants,r$value$variants))
m$demand <- list(0,1)
m$receipts <- c(0,0)
m$sensitivities <- m$investments <- list()
m$make$capacity <- m$make$free_capacity <- 0L
m$offers[[1]]$start_periods <- list(1)
m$offers[[1]]$min_term <- 3
m$offers[[1]]$retainer <- 2
m$offers[[1]]$unit_cost <- 4
m$offers[[1]]$payment_lag <- 1
m$offers[[1]]$start_fee <- 3
s <- sourcing_make_or_buy(model=m)$value$variants$BUY
stopifnot(s$cash_npv == -13,s$contracts$external$end==3,
          identical(unname(vapply(s$cashflows,"[[",0.0,"cash")),c(0,-3,-2,-6,-2)))
m <- example
m$demand <- list(2)
m$receipts <- list(0)
m$sensitivities <- m$investments <- list()
m$make$qualified <- FALSE
m$make$capacity <- m$make$free_capacity <- 0
src <- m$offers[[1]]
src$min_term <- 1
src$unit_cost <- 1
src$retainer <- 0
other <- src
other$id <- "second"
other$unit_cost <- 2
bad <- src
bad$id <- "mismatch"
bad$service_class <- "untested"
m$offers <- list(src,other,bad)
s <- sourcing_make_or_buy(model=m)$value$variants$BUY
stopifnot(s$cash_npv == -3,s$offer_orders$second[[1]]==1,s$offer_orders$mismatch[[1]]==0)
m$offers[[4L]] <- list(id="under-review",functional_unit="completed_module",service_class="tested",lead_periods=0)
r <- sourcing_make_or_buy(model=m)
stopifnot(r$status=="UNDETERMINED",r$value$best=="BUY")
m <- example
m$demand <- list(1)
m$receipts <- list(0)
m$sensitivities <- m$investments <- list()
m$discount_rate <- "0.1"
m$make$capacity <- 1
m$make$free_capacity <- 0
m$make$working_capital_per_unit <- 0
m$offers[[1]]$unit_cost <- 8
m$offers[[1]]$retainer <- 0
m$offers[[1]]$min_term <- 1
m$offers[[1]]$payment_lag <- 1
r <- sourcing_make_or_buy(model=m)
stopifnot(r$status=="OK",abs(r$value$fixed_plan_buy_price_crossing_delta-1.9)<1e-8)
