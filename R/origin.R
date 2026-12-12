.origin_heading <- function(code) {
    if (is.null(code)) return(NULL)
    .scm_require(is.character(code) && length(code)==1L &&
        grepl("^([0-9]{4}|[0-9]{6}|[0-9]{8}|[0-9]{10})$",code),"ERR_CLASSIFICATION")
    substr(code,1L,4L)
}

.origin_electrical <- function(t,as_of,known_at) {
    date <- .scm_day(as_of)
    known <- .scm_day(known_at)
    if (date<as.Date("2025-01-04") || known<as.Date("2025-01-29"))
        return(list(status="UNDETERMINED",code="RULE_VERSION_UNAVAILABLE"))
    heading <- .origin_heading(t$output_code)
    if (is.null(t$producer_party)||is.null(t$destination_party)||is.null(heading))
        return(list(status="UNDETERMINED",code="SCOPE_UNKNOWN"))
    parties <- c(t$producer_party,t$destination_party)
    if (!setequal(parties,c("EU","UK")) || !heading %in% c("8535","8536","8537"))
        return(list(status="NOT_APPLICABLE",code="OUTSIDE_ORIGIN_PROFILE"))
    sufficient <- t$sufficient_processing
    .scm_require(is.null(sufficient)||.ec_bool(sufficient))
    if (identical(sufficient,FALSE))
        return(list(status="FAIL",code="INSUFFICIENT_PRODUCTION",qualifies=FALSE))
    if (is.null(sufficient)||!isTRUE(t$materials_complete)||is.null(t$materials)||
        !is.list(t$materials)||is.null(t$ex_works_price))
        return(list(status="UNDETERMINED",code="PRODUCTION_OR_VALUE_EVIDENCE_MISSING"))
    currency <- .p_id(t$currency)
    base <- .q_nonnegative(t$ex_works_price)
    .scm_require(base[1]>0)
    nom <- adverse <- unknown <- .q(0)
    restricted_seen <- unclassified_seen <- FALSE
    material_ids <- unproven <- rejected <- list()
    proven <- function(p) {
        isTRUE(p$verified) && is.character(p$id) && length(p$id)==1L && nzchar(p$id) &&
            !is.null(p$known_from) && !is.null(p$valid_from) &&
            .scm_day(p$known_from)<=min(date,known) && .scm_day(p$valid_from)<=date &&
            (is.null(p$valid_to)||date<.scm_day(p$valid_to))
    }
    count <- function(q,code) {
        h <- .origin_heading(code)
        nom <<- .q_plus(nom,q)
        if (is.null(h)) {
            unknown <<- .q_plus(unknown,q)
            unclassified_seen <<- TRUE
        } else if (h %in% c(heading,"8538")) {
            adverse <<- .q_plus(adverse,q)
            restricted_seen <<- TRUE
        }
    }
    valid_value <- function(row)
        !is.null(row$value) && (is.null(row$currency)||identical(row$currency,currency))
    for (r in .ec_named(t$materials)) {
        party <- r$origin_party
        partner <- !is.null(party) && party %in% parties
        if (!valid_value(r)) return(list(status="UNDETERMINED",code="MATERIAL_VALUE_BASIS_MISSING"))
        price <- .q_nonnegative(r$value)
        if (partner && proven(r$origin_proof)) next
        credit <- r$production_credit
        if (!is.null(credit)) {
            if (identical(credit$party,t$destination_party) && proven(credit$supplier_declaration) &&
                isTRUE(credit$inputs_complete) && !is.null(credit$nonoriginating_inputs) &&
                is.list(credit$nonoriginating_inputs)) {
                for (part in .ec_named(credit$nonoriginating_inputs)) {
                    if (!valid_value(part)) return(list(status="UNDETERMINED",code="MATERIAL_VALUE_BASIS_MISSING"))
                    count(.q_nonnegative(part$value),part$code)
                }
                material_ids <- c(material_ids,list(r$id))
                next
            }
            rejected <- c(rejected,list(r$id))
        } else if (isTRUE(r$cumulation_requested) && !partner) rejected <- c(rejected,list(r$id))
        if (partner || is.null(party) || identical(party,"unknown")) unproven <- c(unproven,list(r$id))
        count(price,r$code)
        material_ids <- c(material_ids,list(r$id))
    }
    maxnom <- .q_cmp(nom,.q_div(base,.q(2)))<=0
    limit <- .q_div(base,.q(10))
    tolerance <- .q_cmp(.q_plus(adverse,unknown),limit)<=0
    passes <- maxnom || tolerance
    open <- !passes && .q_cmp(adverse,limit)<=0 && unknown[1]>0
    list(status=if(passes) "PASS" else if(open) "UNDETERMINED" else "FAIL",
         qualifies=if(open) NULL else passes,currency=currency,
         nonorigin_value=.q_text(nom),ex_works_price=.q_text(base),nonorigin_share=.q_text(.q_div(nom,base)),
         restricted_heading_value=.q_text(adverse),unclassified_value=.q_text(unknown),
         cth_pass=!restricted_seen && !unclassified_seen,cth_with_tolerance_pass=tolerance,maxnom_pass=maxnom,
         nonorigin_material_ids=material_ids,unproven_origin_ids=unproven,rejected_cumulation_ids=rejected)
}
