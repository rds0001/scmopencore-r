.ppwr_pfas <- function(tx,as_of,known_at) {
    at <- .scm_day(as_of)
    cut <- .scm_day(known_at)
    if (cut<as.Date("2025-01-22")) return(list(status="UNDETERMINED",code="PROFILE_NOT_PUBLISHED"))
    if (at<as.Date("2026-08-12")) return(list(status="NOT_APPLICABLE",code="PPWR_PFAS_BEFORE_START"))
    flag <- function(v) {.scm_require(is.null(v) || .ec_bool(v)); v}
    food <- flag(tx$food_contact_packaging)
    place <- flag(tx$placing_on_union_market)
    if (identical(food,FALSE) || identical(place,FALSE)) return(list(status="NOT_APPLICABLE",code="PPWR_PFAS_OUT_OF_SCOPE"))
    if (is.null(food) || is.null(place)) return(list(status="UNDETERMINED",code="SCOPE_UNKNOWN"))
    other <- flag(tx$other_union_prohibition)
    lab <- tx$assay
    visible <- .eudr_text(lab$source_ref) && !is.null(lab$sample_day) && !is.null(lab$known_from) &&
        .scm_day(lab$sample_day)<=at && .scm_day(lab$known_from)<=cut &&
        (is.null(lab$known_to) || cut<.scm_day(lab$known_to))
    visible <- visible && identical(tx$component_id,lab$component_id)
    if (!visible) lab <- list()
    limits <- c(max_targeted_ppb=25,sum_targeted_ppb=250,all_pfas_ppm=50)
    verdicts <- lapply(names(limits),function(k) {
        v <- lab[[k]]
        if (is.null(v)) return("UNKNOWN")
        low <- .q_nonnegative(v$lower)
        high <- .q_nonnegative(v$upper)
        .scm_require(.q_cmp(low,high)<=0,"ERR_ASSAY_INTERVAL")
        limit <- .q(limits[[k]])
        if (.q_cmp(low,limit)>=0) "EXCEEDS_OR_EQUALS" else if (.q_cmp(high,limit)<0) "BELOW" else "UNKNOWN"
    })
    names(verdicts) <- names(limits)
    fluorine <- lab$total_fluorine_mg_kg
    requested <- flag(tx$proof_requested)
    documented <- flag(lab$fluorine_attribution_documented)
    evidence <- "UNKNOWN"
    if (identical(requested,FALSE) || (!is.null(fluorine) && .q_cmp(.q_nonnegative(fluorine),.q(50))<=0))
        evidence <- "NOT_TRIGGERED"
    else if (isTRUE(requested) && !is.null(fluorine)) evidence <- if(isTRUE(documented)) "PROVIDED" else "OUTSTANDING"
    status <- if (isTRUE(other) || "EXCEEDS_OR_EQUALS" %in% verdicts) "BLOCK" else if (
        is.null(other) || "UNKNOWN" %in% verdicts || evidence %in% c("UNKNOWN","OUTSTANDING")) "UNDETERMINED" else "PASS"
    list(status=status,concentrations=verdicts,fluorine_proof=evidence,source_ref=lab$source_ref)
}
