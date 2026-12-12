library(scmopencore)
guide <- readLines(system.file("guide","EUDR_ROLES.md",package="scmopencore"),warn=FALSE)
start <- match("```json",guide)
end <- min(which(seq_along(guide)>start & guide=="```"))
examples <- jsonlite::fromJSON(paste(guide[seq.int(start+1L,end-1L)],collapse="\n"),simplifyVector=FALSE)
check <- function(t,status,field=NULL) {
    r <- trade_eudr(t,substr(t$market_at,1,10),substr(t$review_at,1,10))
    stopifnot(identical(r$status,status))
    if(!is.null(field)) stopifnot(field %in% unlist(c(r$value$failed,r$value$missing)))
    r$value
}
t <- examples$trader
stopifnot(check(t,"PASS")$retention_until=="2033-02-28")
t$retained_through <- "2033-02-27"
invisible(check(t,"BLOCK","retention"))
t <- examples$trader
t$incoming[[1]]$references <- list()
t$incoming[[1]]$transition <- list(first_placed_on="2027-06-29",qualifies_small_at_2024_cutoff=TRUE,eutr_annex=FALSE,
                                   known_from="2027-07-15",proof_id="import-0004",verified=TRUE)
stopifnot(identical(check(t,"NOT_APPLICABLE")$transition_parts,list("in-2")))
t$incoming[[1]]$transition$first_placed_on <- "2027-06-30"
invisible(check(t,"BLOCK","in-2.references"))
t <- examples$trader
t$is_sme <- FALSE
t$registered_at <- t$market_at
t$registration_id <- "REG"
t$review_at <- t$market_at
invisible(check(t,"BLOCK","registration"))
t$registered_at <- "2027-10-10T10:15:00Z"
t$action <- "export"
t$role <- "downstream_operator"
t$export_state <- "NL"
t$production_member_state <- "PT"
t$review_at <- "2028-03-01T00:00:00Z"
risk <- list(id="new",aware_at="2028-02-29T11:00:00Z",kind="substantiated",notifications=list(),
             verification=list(id="DD-1",verified_at="2028-02-29T12:05:00Z",due_diligence_exercised=TRUE,negligible_risk=TRUE))
t$risk_events <- list(risk)
invisible(check(t,"BLOCK","new.authority:NL"))
t$risk_events[[1]]$notifications <- list(list(id="ack",to="authority:NL",sent_at="2028-02-29T11:03:00Z",immediate=TRUE))
invisible(check(t,"PASS"))
t$risk_events[[1]]$aware_at <- "2028-02-29T18:00:00Z"
t$risk_events[[1]]$notifications[[1]]$to <- "authority:PT"
t$risk_events[[1]]$notifications[[1]]$sent_at <- "2028-02-29T18:05:00Z"
invisible(check(t,"PASS"))
t <- examples$primary
invisible(check(t,"PASS"))
t$primary$declaration$assigned_at <- t$market_at
t$review_at <- t$market_at
invisible(check(t,"BLOCK","declaration.assignment"))
t <- examples$primary
t$risk_events <- list(list(id="mix",aware_at="2028-02-29T10:00:00Z",kind="risk",notifications=list()))
invisible(check(t,"BLOCK","mix.authority:PT"))
t$risk_events[[1]]$notifications <- list(list(id="receipt",to="authority:PT",sent_at="2028-02-29T10:03:00Z",immediate=TRUE))
invisible(check(t,"UNDETERMINED","mix.verification"))
t$risk_events[[1]]$verification <- list(id="v",verified_at="2028-02-29T11:30:00Z",due_diligence_exercised=TRUE,
                                        negligible_risk=TRUE,article_10_assessment=TRUE,article_11_mitigation=TRUE)
invisible(check(t,"PASS"))
t$risk_events[[1]]$verification$article_11_mitigation <- FALSE
invisible(check(t,"BLOCK","mix.article_11_mitigation"))
t <- examples$primary
t$required_plot_ids <- c("East","Missing")
invisible(check(t,"UNDETERMINED","Missing.location"))
t$required_plot_ids <- c("East","East")
invisible(check(t,"ERROR"))
t <- examples$trader
t$commodity <- "wood"
t$eutr_annex <- TRUE
t$produced_from <- "2023-06-01"
t$produced_to <- "2023-06-02"
t$first_placed_on <- "2029-12-31"
r <- trade_eudr(t,"2029-12-31","2029-12-31")
stopifnot(r$value$code=="LEGACY_TIMBER_ARTICLE_3_REQUIRED")

t <- examples$primary
t$facts$low_risk_country$known_to <- substr(t$market_at,1,10)
invisible(check(t,"UNDETERMINED","low_risk_country"))
