# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.eee_weight <- function(transaction,as_of,known_at) {
  cut <- .scm_day(known_at)
  if (.scm_day(as_of)<as.Date("2017-05-09") || cut<as.Date("2017-04-19"))
    return(list(status="UNDETERMINED",code="EEE_WEIGHT_VERSION_OUTSIDE_WINDOW"))
  excluded <- c("packaging","batteries_accumulators","instructions_manuals","nonelectrical_accessories","consumables")
  items <- transaction[["items"]]
  items <- if (is.null(items)) list() else .p_named(items)
  rows <- unresolved <- list()
  total <- .q(0)
  for (key in .p_sort(names(items))) {
    row <- items[[key]]
    if (is.null(row$in_scope) || !.eudr_text(row$source_ref) || is.null(row$known_from) || .scm_day(row$known_from)>cut) {
      unresolved[[length(unresolved)+1L]] <- key
      next
    }
    .scm_require(.ec_bool(row$in_scope))
    if (!row$in_scope) {
      rows[[length(rows)+1L]] <- list(id=key,assessment="OUT_OF_SCOPE")
      next
    }
    parts <- row$excluded_kg
    if (!is.list(parts) || length(parts)!=length(excluded) || !setequal(names(parts),excluded) ||
        any(vapply(parts,is.null,TRUE)) || is.null(row$gross_kg) || is.null(row$count)) {
      unresolved[[length(unresolved)+1L]] <- key
      next
    }
    count <- .p_day(row$count)
    gross <- .q_nonnegative(row$gross_kg)
    removed <- Reduce(.q_plus,lapply(parts,.q_nonnegative),init=.q(0))
    .scm_require(.q_cmp(removed,gross)<=0,"ERR_EXCLUSIONS_EXCEED_GROSS")
    net <- .q_plus(gross,removed,-1)
    mass <- .q_mul(net,.q(count))
    rows[[length(rows)+1L]] <- list(id=key,assessment="CALCULATED",count=count,
      excluded_kg_per_unit=.q_text(removed),eee_kg_per_unit=.q_text(net),eee_kg=.q_text(mass),source_ref=row$source_ref)
    total <- .q_plus(total,mass)
  }
  complete <- length(rows)>0 && isTRUE(transaction$items_complete) && !length(unresolved)
  result <- list(status=if(complete) "OK" else "UNDETERMINED",items=rows,unresolved=unresolved,accounted_kg=.q_text(total))
  if (complete) result$total_eee_kg <- .q_text(total)
  result
}
