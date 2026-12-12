library(scmopencore)
example <- function() jsonlite::fromJSON(system.file("extdata", "recall_cycle.json", package="scmopencore", mustWork=TRUE), simplifyVector=FALSE)
x <- example()
r <- plan_recall(x)
s <- r$selective; b <- r$blanket; o <- r$observed
# Costs for A and B are 10+3+7+1 and 10+3+2+12 respectively.
# Service emissions are 4+1+2+0.5 and 4+1+1+5. Cash begins at EUR 15.
stopifnot(r$status=="OK",identical(unlist(r$affected_assets,use.names=FALSE),"A"),
          s$cost=="21",b$cost=="48",s$kg_co2e=="7.5",b$kg_co2e=="18.5",
          r$selective_minus_blanket$cost=="-27",r$selective_minus_blanket$kg_co2e=="-11",
          r$selective_minus_blanket$peak_funding=="-27",r$selective_minus_blanket$exchanges==-1)
stopifnot(identical(vapply(s$movements,function(e) e$kind,""),c("exchange","returned","repair","release")),
          identical(vapply(s$movements,function(e) e$day,0L),c(1L,2L,3L,5L)),
          identical(vapply(s$movements,function(e) e$serviceable,0L),c(1L,1L,1L,2L)),
          identical(vapply(b$cash$trace,function(e) e$balance,""),c("5","-8","-20","-33")))
second <- Filter(function(e) e$asset=="B",b$movements)
stopifnot(identical(vapply(second,function(e) e$kind,""),c("exchange","returned","scrap","new_receipt")),
          identical(vapply(second,function(e) e$day,0L),c(3L,4L,5L,5L)),
          o$ending_serviceable$CTRL==1L,o$core_state$A=="in_repair",o$core_state$B=="installed",
          o$cost=="20",o$kg_co2e=="7",o$cash$closing=="5")
x$known_at <- 6L
stopifnot(plan_recall(x)$observed$ending_serviceable$CTRL==2L)
x$restoration$observations[[4]]$qualified <- FALSE
o <- plan_recall(x)$observed
stopifnot(o$status=="UNDETERMINED",o$pending_evidence[[1]]=="O4",o$core_state$A=="in_repair")
x <- example(); x$items[[1]]$blocked <- TRUE
r <- plan_recall(x)
stopifnot(r$status=="BLOCK",r$selective$core_state$A=="quarantine",r$observed$core_state$A=="quarantine",is.null(r$selective_minus_blanket))
x <- example(); x$restoration$units$B$access <- NULL
r <- plan_recall(x)
stopifnot(r$status=="UNDETERMINED",r$blanket$issues$B=="EVIDENCE_MISSING",is.null(r$selective_minus_blanket))
x <- example(); x$events[[1]]$complete <- FALSE
r <- plan_recall(x)
stopifnot(r$status=="UNDETERMINED",r$coverage_gaps[[1]]=="install",is.null(r$selective_minus_blanket))
x <- example(); x$asset_lots$B <- "X"; x$restoration$units$B$item <- "X"
stopifnot(plan_recall(x)$code=="ERR_RECALL_ITEM_QUANTITY")
x <- example(); x$known_at <- 6L; x$restoration$observations[[3]] <- NULL
stopifnot(plan_recall(x)$code=="ERR_RECALL_CUSTODY")
x <- example(); x$restoration$observations[[5]]$amount <- "11"
stopifnot(plan_recall(x)$code=="ERR_RECALL_PAYMENT")

x <- example(); x$affected <- list("RAW"); x$events[[1]]$sequence <- 1L
x$events <- c(list(list(id="made",day=0L,sequence=0L,known_day=0L,inputs=list("RAW"),outputs=list("X"),assets=list(),complete=TRUE)),x$events)
r <- plan_recall(x)
stopifnot(r$missed_by_serial_list[[1]]=="A",r$serial_list_only$exchanges==0L,r$selective$exchanges==1L)
x <- example()
x$teams[[1]]$spares$KIT <- 3
x$asset_jobs$A$spares_required$KIT <- 2
journal <- x$restoration$observations
journal[[1]]$withdrawals <- list(CTRL=1,KIT=1)
journal[[5]]$amount <- "4";journal[[5]]$transaction_id <- "WIRE-1"
journal[[6]] <- journal[[5]]; journal[[6]]$id <- "MIRROR"
x$restoration$observations <- journal
r <- plan_recall(x)
stopifnot(r$selective$ending_serviceable$KIT==1,r$observed$ending_serviceable$KIT==2,
          r$observed$cash$closing=="11",r$observed$outstanding_amount=="16")
