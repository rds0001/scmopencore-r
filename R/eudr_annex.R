# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.eua_visible <- function(row,day,known) {
    if(is.null(row$valid_from) || is.null(row$known_from)) return(FALSE)
    for (fields in list(c("valid_from","valid_to"),c("known_from","known_to"))) {
        lo <- .scm_day(row[[fields[1]]])
        hi <- if(!is.null(row[[fields[2]]])) .scm_day(row[[fields[2]]])
        .scm_require(is.null(hi) || lo<hi,"ERR_ANNEX_EVIDENCE_INTERVAL")
        when <- if(fields[1]=="valid_from") day else known
        if(when<lo || (!is.null(hi) && when>=hi)) return(FALSE)
    }
    TRUE
}

.eua_annex <- function(product,day,known) {
    base <- list(branch="annex_i",annex_in_scope=NULL,commodity=NULL,matched_prefix=NULL,
                 entry_applies_from=NULL,evidence_ids=list())
    outcome <- function(status,code,...) {
        values <- list(...)
        c(base[setdiff(names(base),names(values))],values,list(status=status,code=code))
    }
    if(day<as.Date("2023-06-29")) return(outcome("UNDETERMINED","RULE_VERSION_UNAVAILABLE"))
    current <- day>=as.Date("2026-09-18")
    revised <- day>=as.Date("2025-12-26")
    publication <- if(current) "2026-09-17" else if(revised) "2025-12-23" else "2023-06-09"
    if(known<as.Date(publication)) return(outcome("UNDETERMINED","RULE_VERSION_UNAVAILABLE"))
    base$source <- if(current) "32026R2102" else if(revised) "32025R2650" else "32023R1115"
    base$legal_version <- if(current) "2026-09-18" else if(revised) "2025-12-26" else "2023-06-29"
    base$sources <- as.list(c("32023R1115",if(revised) "32025R2650",if(current) "32026R2102"))
    base$source_locator <- "Annex I"
    .scm_require(!is.null(product) && is.list(product),"ERR_ANNEX_PRODUCT")
    raw <- product$cn_code
    if(is.null(raw)) return(outcome("UNDETERMINED","ANNEX_CLASSIFICATION_MISSING"))
    .scm_require(.eudr_text(raw) && grepl("^([0-9]{8}|[0-9]{4} [0-9]{2} [0-9]{2})$",raw),"ERR_CN8")
    cn <- gsub(" ","",raw,fixed=TRUE)
    base$cn_code <- cn
    if(!.eudr_text(product$classification_id) || !.eua_visible(product,day,known))
        return(outcome("UNDETERMINED","ANNEX_CLASSIFICATION_MISSING"))
    base$evidence_ids <- list(product$classification_id)
    edition <- if(current) "2026" else "original"
    matches <- Filter(function(r) r[[1]]==edition && startsWith(cn,r[[3]]) && !(revised && r[[3]]=="49"),.eua_rows)
    if(!length(matches)) return(outcome("NOT_APPLICABLE","OUTSIDE_ANNEX",annex_in_scope=FALSE))
    row <- matches[[which.max(vapply(matches,function(r) nchar(r[[3]]),integer(1)))]]
    base$commodity <- row[[2]]
    base$matched_prefix <- row[[3]]
    base$ex <- row[[4]]
    if(!is.null(row[[5]])) base$entry_applies_from <- row[[5]]
    if(current && row[[3]]=="0102" && !any(startsWith(cn,c("010221","010229"))))
        return(outcome("NOT_APPLICABLE","ANNEX_EXCLUSION",annex_in_scope=FALSE,exclusions=list("cattle_subheading")))
    if(!is.null(row[[5]]) && day<as.Date(row[[5]])) return(outcome("NOT_APPLICABLE","BEFORE_ANNEX_APPLICATION"))
    fields <- c(relevant_commodity=TRUE,lifecycle_waste_exclusion=FALSE)
    if(row[[4]]) fields["description_matches"] <- TRUE
    fields[row[[6]]] <- FALSE
    if(current) fields[c("sample_exclusion","test_exclusion")] <- FALSE
    missing <- excluded <- character()
    ids <- product$classification_id
    facts <- product$facts
    .scm_require(is.null(facts)||is.list(facts),"ERR_ANNEX_FACTS")
    for(k in sort(names(fields),method="radix")) {
        r <- facts[[k]]
        .scm_require(is.null(r)||is.list(r),"ERR_ANNEX_FACTS")
        if(!.eudr_text(r$id) || !.eua_visible(r,day,known)) {missing <- c(missing,k); next}
        .scm_require(is.null(r$value)||.ec_bool(r$value),"ERR_ANNEX_FACTS")
        if(is.null(r$value)) {missing <- c(missing,k); next}
        ids <- c(ids,r$id)
        if(r$value!=fields[k]) excluded <- c(excluded,k)
    }
    base$evidence_ids <- .eudr_vec(ids)
    if(length(excluded)) return(outcome("NOT_APPLICABLE","ANNEX_EXCLUSION",annex_in_scope=FALSE,exclusions=as.list(excluded)))
    if(length(missing)) return(outcome("UNDETERMINED","ANNEX_FACTS_MISSING",missing=as.list(missing)))
    outcome("OK","ANNEX_INCLUDED",annex_in_scope=TRUE)
}
