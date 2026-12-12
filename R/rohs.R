# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.rohs_screen <- function(transaction, as_of, known_at) {
  cut <- .scm_day(known_at)
  if (min(.scm_day(as_of),cut)<as.Date("2026-07-01"))
    return(list(status="UNDETERMINED",code="ROHS_VERSION_OUTSIDE_WINDOW"))
  limits <- c(PB=1000,HG=1000,CR_VI=1000,PBB=1000,PBDE=1000,
              DEHP=1000,BBP=1000,DBP=1000,DIBP=1000,CD=100)
  records <- transaction[["materials"]]
  materials <- if (is.null(records)) list() else .p_named(records)
  rows <- list()
  statuses <- character()
  for (material in .p_sort(names(materials))) {
    record <- materials[[material]]
    readings <- record$measurements
    .scm_require(!length(readings) || (is.list(readings) && !is.null(names(readings)) &&
      !anyDuplicated(names(readings)) && all(names(readings) %in% names(limits))), "ERR_ROHS_ANALYTE")
    for (analyte in .p_sort(names(limits))) {
      reading <- readings[[analyte]]
      state <- "UNDETERMINED"
      evidence <- list()
      limit <- limits[[analyte]]
      if (identical(record$basis,"homogeneous_material") && identical(reading$unit,"mg/kg") &&
          .eudr_text(reading$source_ref) && !is.null(reading$known_from) &&
          .scm_day(reading$known_from)<=cut && !is.null(reading$lower) && !is.null(reading$upper)) {
        low <- .q_nonnegative(reading$lower)
        high <- .q_nonnegative(reading$upper)
        .scm_require(.q_cmp(low,high)<=0 && .q_cmp(high,.q(1000000))<=0,"ERR_CONCENTRATION_INTERVAL")
        evidence <- list(lower_mg_per_kg=.q_text(low),upper_mg_per_kg=.q_text(high),
                         source_ref=reading$source_ref,known_from=reading$known_from)
        if (.q_cmp(high,.q(limit))<=0) state <- "WITHIN_LIMIT"
        else if (.q_cmp(low,.q(limit))>0) state <- "ABOVE_LIMIT"
      }
      rows[[length(rows)+1L]] <- c(list(material=material,analyte=analyte,
        limit_mg_per_kg=as.character(limit),assessment=state),evidence)
      statuses <- c(statuses,state)
    }
  }
  complete <- isTRUE(transaction$materials_complete) && length(rows)>0
  status <- if ("ABOVE_LIMIT" %in% statuses) "REVIEW" else if (!complete || "UNDETERMINED" %in% statuses) "UNDETERMINED" else "PASS"
  list(status=status,materials_complete=complete,results=rows,annex_source="02011L0065-20260701")
}
