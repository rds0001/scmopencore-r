.remediation_assess <- function(transaction, profile, as_of, known_at) {
    date <- .scm_day(as_of)
    knowledge <- .scm_day(known_at)
    plans <- .ec_named(profile$required_actions)
    .scm_require(length(plans)>0L,"ERR_EMPTY_PLAN")
    rows <- .ec_named(transaction$actions)
    .scm_require(all(names(rows) %in% names(plans)), "ERR_ACTION_SCOPE")
    failed <- unresolved <- FALSE
    decisions <- list()
    for (id in names(plans)) {
        plan <- plans[[id]]
        risk <- .p_id(plan$risk)
        deadline <- .scm_day(plan$due)
        evidence_date <- function(e) {
            if (is.null(e)) return(NULL)
            observed <- .scm_day(e$date)
            if (.scm_day(e$known_from)>knowledge || observed>date) return(NULL)
            .p_id(e$source)
            .scm_require(identical(e$risk,risk),"ERR_ACTION_SCOPE")
            observed
        }
        row <- rows[[id]]
        completion <- evidence_date(row$completion)
        checked <- evidence_date(row$effectiveness)
        timing <- if (is.null(completion)) {
            if (date>deadline) "OVERDUE_UNCONFIRMED" else "OPEN"
        } else if (completion<=deadline) "ON_TIME" else "LATE"
        effect <- "UNVERIFIED"
        if (!is.null(checked) && !is.null(completion)) {
            .scm_require(checked>=completion,"ERR_EFFECT_BEFORE_ACTION")
            .scm_require(.ec_bool(row$effectiveness$effective),"ERR_EFFECT_FINDING")
            effect <- if (row$effectiveness$effective) "CONFIRMED" else "INEFFECTIVE"
        }
        failed <- failed || effect=="INEFFECTIVE"
        unresolved <- unresolved || timing!="ON_TIME" || effect!="CONFIRMED"
        decisions[[id]] <- list(risk=risk,timeliness=timing,effectiveness=effect)
    }
    list(status=if (failed) "BLOCK" else if (unresolved) "UNDETERMINED" else "PASS",actions=decisions)
}
