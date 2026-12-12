# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.service_retrofit_buy <- function(profile,scenarios,evaluate,...) {
  known <- .p_day(profile$known_day)
  legacy <- vapply(profile$legacy_revisions,.p_id,"")
  .p_check(length(legacy)>0 && is.list(profile$assets) && is.list(profile$events))
  # Length-prefix the serial to distinguish composite keys containing delimiters.
  key_of <- function(serial,generation) {
    serial <- .p_id(serial)
    paste0(nchar(serial),":",serial,.p_id(generation))
  }
  assets <- list()
  for(row in profile$assets) {
    key <- key_of(row$id,row$generation)
    start <- if(is.null(row$start_day)) 0 else .p_day(row$start_day)
    end <- if(is.null(row$end_day)) Inf else .p_day(row$end_day)
    .p_check(start<end && is.null(assets[[key]]),"ERR_ASSET_GENERATION")
    for(previous in assets) {
      if(identical(previous$serial,row$id))
        .p_check(end<=previous$start || start>=previous$end,"ERR_ASSET_GENERATION")
    }
    assets[[key]] <- list(serial=row$id,revision=.p_id(row$revision),start=start,end=end)
  }
  .p_check(length(assets)>0,"ERR_ASSET_GENERATION")
  paths <- .p_named(scenarios)
  sizes <- unique(vapply(paths,function(row) length(row$returns),integer(1)))
  .p_check(length(sizes)==1L && sizes>0)
  horizon <- sizes[[1]]
  revised <- lapply(assets,function(a) rep(a$revision,horizon))
  completed <- list()
  cost <- 0
  visible <- .p_named(Filter(function(row) .p_day(row$known_day)<=known,profile$events))
  events <- Filter(function(row) {
    status <- .p_id(row$status)
    .p_check(status %in% c("completed","planned","cancelled"))
    if(status!="completed") return(FALSE)
    t <- .p_day(row$day)
    .p_check(t<=row$known_day,"ERR_COMPLETION_EVIDENCE")
    t<horizon
  },visible)
  last <- list()
  ordered <- order(vapply(events,function(r) r$day,0.0),as.character(names(events)),method="radix")
  for(i in ordered) {
    r <- events[[i]]
    key <- key_of(r$asset_id,r$generation)
    asset <- assets[[key]]
    .p_check(!is.null(asset) && asset$start<=r$day && r$day<asset$end,"ERR_ASSET_GENERATION")
    .p_check(is.null(last[[key]]) || last[[key]]!=r$day,"ERR_REVISION_SEQUENCE")
    old <- .p_id(r$from_revision)
    new <- .p_id(r$to_revision)
    .p_check(revised[[key]][r$day+1L]==old && new!=old,"ERR_REVISION_SEQUENCE")
    .p_check(is.character(r$evidence_id) && length(r$evidence_id)==1L &&
             !is.na(r$evidence_id) && nzchar(trimws(r$evidence_id)),"ERR_COMPLETION_EVIDENCE")
    charge <- .p_dec(r$cost)
    cost <- .p_limit(cost+charge)
    last[[key]] <- r$day
    revised[[key]][seq.int(r$day+1L,horizon)] <- new
    completed[[length(completed)+1L]] <- list(id=r$id,asset_id=r$asset_id,generation=r$generation,
      day=r$day,from_revision=old,to_revision=new,evidence_id=r$evidence_id,cost=.p_txt(charge))
  }

  before <- after <- paths
  trace <- list()
  for(name in names(paths)) {
    row <- paths[[name]]
    .p_check(!("demand" %in% names(row)),"ERR_DOUBLE_COUNTED_DEMAND")
    base <- actual <- numeric(horizon)
    covered <- character()
    for(item in row$asset_demand) {
      key <- key_of(item$asset_id,item$generation)
      asset <- assets[[key]]
      .p_check(!is.null(asset) && !key %in% covered,"ERR_ASSET_GENERATION")
      covered <- c(covered,key)
      units <- .c_vec(item$quantities,horizon,parse=.p_day)
      periods <- seq_len(horizon)-1L
      .p_check(all(units==0 | (periods>=asset$start & periods<asset$end)),"ERR_INACTIVE_DEMAND")
      if(asset$revision %in% legacy) base <- .p_limit(base+units)
      actual <- .p_limit(actual+units*(revised[[key]] %in% legacy))
    }
    .p_check(setequal(covered,names(assets)),"ERR_INCOMPLETE_ASSET_DEMAND")
    before[[name]]$demand <- base
    after[[name]]$demand <- actual
    trace[[name]] <- list(legacy_demand=as.list(actual),without_retrofit_demand=as.list(base))
  }

  observed <- evaluate(unname(after),...)
  if(!is.null(observed$status) && observed$status!="OK") return(observed)
  counterfactual <- evaluate(unname(before),...)
  charge <- function(amount) .p_txt(.p_dec(amount,FALSE)+cost)
  observed$expected_cost <- charge(observed$expected_cost)
  observed$alternatives <- lapply(observed$alternatives,function(choice) {
    choice$expected_cost <- charge(choice$expected_cost)
    choice
  })
  observed$scenarios <- lapply(observed$scenarios,function(outcome) {
    outcome$cost <- charge(outcome$cost)
    outcome
  })
  c(observed,list(known_day=known,retrofit_cost=.p_txt(cost),completed_events=completed,
                  demand_paths=trace,without_retrofit=counterfactual,
                  expected_cost_saving=.p_txt(.p_dec(counterfactual$expected_cost,FALSE)-
                                              .p_dec(observed$expected_cost,FALSE))))
}
