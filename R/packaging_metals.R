.ppwr_metals <- function(tx,as_of,known_at) {
    at <- .scm_day(as_of)
    cut <- .scm_day(known_at)
    result <- function(status,code) list(status=status,code=code)
    if(cut<as.Date("2025-01-22")) return(result("UNDETERMINED","PROFILE_NOT_PUBLISHED"))
    if(at<as.Date("2026-08-12")) return(result("NOT_APPLICABLE","PPWR_BEFORE_START"))
    visible <- function(r) .eudr_text(r$source_ref) && !is.null(r$known_from) &&
        .scm_day(r$known_from)<=cut && (is.null(r$known_to) || cut<.scm_day(r$known_to))
    scope <- tx$placing_on_union_market
    .scm_require(is.null(scope) || .ec_bool(scope))
    if(!isTRUE(scope)) return(result(if(is.null(scope)) "UNDETERMINED" else "NOT_APPLICABLE","MARKET_SCOPE"))
    lab <- tx$assay
    if(!.eudr_text(tx$component_id) || !identical(lab$component_id,tx$component_id) || !visible(lab) ||
       is.null(lab$sample_day) || .scm_day(lab$sample_day)>at) return(result("UNDETERMINED","ASSAY_UNAVAILABLE"))
    low <- high <- .tariff_decimal(0)
    limit <- .tariff_decimal(100)
    complete <- TRUE
    for(k in c("lead","cadmium","mercury","chromium_vi")) {
        value <- lab$mg_per_kg[[k]]
        if(is.null(value)) {complete <- FALSE; next}
        a <- .tariff_decimal(value$lower)
        b <- .tariff_decimal(value$upper)
        .scm_require(.tariff_cmp(a,b)<=0,"ERR_ASSAY_INTERVAL")
        low <- .tariff_sum(low,a)
        high <- .tariff_sum(high,b)
    }
    if(complete && .tariff_cmp(high,limit)<=0) return(result("PASS","WITHIN_SUM_LIMIT"))
    if(.tariff_cmp(low,limit)<=0) return(result("UNDETERMINED","ASSAY_INCONCLUSIVE"))
    if(identical(tx$derogation,"none")) return(result("BLOCK","SUM_LIMIT_EXCEEDED"))
    if(identical(tx$derogation,"recycled_glass") || identical(tx$derogation,"crystal_glass")) {
        e <- tx$glass_evidence
        if(!visible(e) || !identical(e$component_id,tx$component_id) || is.null(e$effective_day) ||
           .scm_day(e$effective_day)>at) return(result("UNDETERMINED","GLASS_EVIDENCE_UNAVAILABLE"))
        if(identical(tx$derogation,"crystal_glass")) return(.ppwr_crystal(e,at,cut))
        return(.ppwr_glass(e,at,visible))
    }
    if(!identical(tx$derogation,"plastic_crate_or_pallet")) return(result("UNDETERMINED","DEROGATION_REVIEW"))
    e <- tx$loop_evidence
    if(!visible(e) || !identical(e$component_id,tx$component_id) || is.null(e$effective_day) ||
       .scm_day(e$effective_day)>at) return(result("UNDETERMINED","LOOP_EVIDENCE_UNAVAILABLE"))
    keys <- c("plastic_crate_or_pallet","closed_controlled_chain","controlled_recycling","crate_pallet_recyclate",
        "other_material_technically_minimal","no_intentional_introduction","excess_from_recyclate_only",
        "permanent_visible_id","retired_units_authorised_disposal_or_recycling","inventory_accountability",
        "applicable_declaration_and_reporting_met","four_year_document_availability")
    checks <- stats::setNames(lapply(keys,function(k) e[[k]]),keys)
    .scm_require(all(vapply(checks,function(v) is.null(v) || .ec_bool(v),FALSE)))
    share <- e$other_material_percent
    checks["other_material_limit"] <- list(if(!is.null(share)) {
        share <- .tariff_decimal(share)
        .scm_require(.tariff_cmp(share,limit)<=0)
        .tariff_cmp(share,.tariff_decimal(20))<=0
    })
    sent <- e$dispatched
    back <- e$returned_to_authorised_recipient
    closed <- e$lifecycle_complete
    .scm_require(is.null(closed) || .ec_bool(closed))
    checks["return_rate"] <- list(if(!is.null(sent) && !is.null(back)) {
        .scm_require(is.numeric(sent) && is.numeric(back) && sent==trunc(sent) && back==trunc(back) &&
            back>=0 && back<=sent)
        meets <- .tariff_cmp(.tariff_product(.tariff_decimal(back),.tariff_decimal(10)),
                              .tariff_product(.tariff_decimal(sent),.tariff_decimal(9)))>=0
        if(sent>0 && (meets || isTRUE(closed))) meets
    })
    failed <- .p_sort(names(checks)[vapply(checks,identical,FALSE,FALSE)])
    missing <- .p_sort(names(checks)[vapply(checks,is.null,FALSE)])
    list(status=if(length(failed)) "BLOCK" else if(length(missing)) "UNDETERMINED" else "PASS",
         code="PLASTIC_LOOP",failed=as.list(failed),missing=as.list(missing))
}
