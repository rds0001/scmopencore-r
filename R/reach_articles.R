# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.reach_recipient_screen <- function(transaction,as_of,known_at) {
  at <- .scm_day(as_of)
  cut <- .scm_day(known_at)
  if (min(at,cut)<as.Date("2026-06-22"))
    return(list(status="UNDETERMINED",code="REACH_VERSION_OUTSIDE_WINDOW"))
  if (!identical(transaction$recipient_kind,"professional"))
    return(list(status="UNDETERMINED",code="CHECK_RECIPIENT_ROUTE"))
  cnd <- transaction$candidate
  if (!.eudr_text(cnd$name) || !.eudr_text(cnd$source_ref) || is.null(cnd$included_from) ||
      is.null(cnd$known_from) || .scm_day(cnd$known_from)>cut)
    return(list(status="UNDETERMINED",code="CANDIDATE_EVIDENCE_MISSING"))
  if (.scm_day(cnd$included_from)>at)
    return(list(status="NOT_APPLICABLE",code="SUBSTANCE_NOT_YET_LISTED"))
  recipient <- transaction$recipient_id
  if (!.eudr_text(recipient)) return(list(status="UNDETERMINED",code="RECIPIENT_EVIDENCE_MISSING"))
  articles <- transaction[["articles"]]
  articles <- if (is.null(articles)) list() else .p_named(articles)
  rows <- list()
  for (key in .p_sort(names(articles))) {
    row <- articles[[key]]
    result <- list(article=key,assessment="UNDETERMINED")
    if (identical(row$basis,"article") && identical(row$unit,"g") &&
        identical(row$substance,cnd$name) && .eudr_text(row$source_ref) && !is.null(row$known_from) &&
        .scm_day(row$known_from)<=cut && !is.null(row$substance_g) && !is.null(row$article_g)) {
      amt <- .q_nonnegative(row$substance_g)
      mass <- .q_nonnegative(row$article_g)
      .scm_require(.q_cmp(mass,.q(0))>0)
      .scm_require(.q_cmp(amt,mass)<=0,"ERR_SUBSTANCE_MASS")
      result$source_ref <- row$source_ref
      result$substance_g <- .q_text(amt)
      result$article_g <- .q_text(mass)
      if (.q_cmp(.q_mul(amt,.q(1000)),mass)<=0) result$assessment <- "WITHIN_THRESHOLD"
      else {
        result$assessment <- "INFORMATION_REQUIRED"
        n <- row$notice
        if (identical(n$recipient_id,recipient) && identical(n$substance,cnd$name) &&
            identical(n$article_id,key) && isTRUE(n$safe_use_information_complete) &&
            .eudr_text(n$source_ref) && !is.null(n$provided_on) && !is.null(n$known_from) &&
            .scm_day(n$provided_on)<=min(at,cut) && .scm_day(n$known_from)<=cut) {
          result$assessment <- "INFORMATION_PROVIDED"
          result$notice_ref <- n$source_ref
        }
      }
    }
    rows[[length(rows)+1L]] <- result
  }
  states <- vapply(rows,"[[","","assessment")
  complete <- length(rows)>0 && isTRUE(transaction$articles_complete)
  status <- if ("INFORMATION_REQUIRED" %in% states) "REVIEW" else if (!complete || "UNDETERMINED" %in% states) "UNDETERMINED" else "PASS"
  list(status=status,articles_complete=complete,articles=rows,substance=cnd$name)
}
