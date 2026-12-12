# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.freight_output <- function(elements,report,calculate) {
  .scm_require(is.list(report))
  text <- function(x) is.character(x) && length(x)==1L && !is.na(x) && nzchar(trimws(x))
  service <- report$id
  kind <- report$service_kind
  when <- report$as_of
  known <- report$known_at
  empty <- structure(list(),names=character())
  result <- list(service_id=service,service_kind=kind,as_of=when,known_at=known,
                 legal_source="http://data.europa.eu/eli/reg/2026/1030/oj",applies_from="2030-12-02",
                 service_total_kg_co2e=NULL,activity_quantity=NULL,activity_unit=NULL,intensity=NULL,
                 intensity_unit=NULL,known_kg_wtw=NULL,missing=list(),evidence=empty)
  stop_at <- function(status,code) c(result,list(status=status,code=code))
  if(!text(when) || !text(known)) return(stop_at("UNDETERMINED","REPORT_DATE_MISSING"))
  .scm_day(when)
  .scm_day(known)
  if(known<"2026-05-12") return(stop_at("UNDETERMINED","LEGAL_TEXT_NOT_YET_PUBLISHED"))
  if(when<"2030-12-02") return(stop_at("NOT_APPLICABLE","BEFORE_ARTICLE_9_3_APPLICATION"))
  if(!text(service) || !text(kind) || !(kind %in% c("freight_transport","freight_hub")))
    return(stop_at("UNDETERMINED","FREIGHT_SERVICE_NOT_IDENTIFIED"))

  current <- function(r) {
    if(!is.list(r) || !all(vapply(r[c("id","known_from","valid_from")],text,FALSE))) return(FALSE)
    contains <- function(start,end,at) {
      lo <- .scm_day(start)
      hi <- if(is.null(end)) NULL else .scm_day(end)
      .scm_require(is.null(hi) || lo<hi,"ERR_EVIDENCE_INTERVAL")
      lo<=at && (is.null(hi) || at<hi)
    }
    contains(r$known_from,r$known_to,.scm_day(known)) && contains(r$valid_from,r$valid_to,.scm_day(when))
  }
  scope <- report$scope
  if(!current(scope)) return(stop_at("UNDETERMINED","SCOPE_EVIDENCE_MISSING"))
  result$scope_evidence_id <- scope$id
  scope_fields <- c("origin_in_union","destination_in_union","disaggregated","disclosure_basis","actor_role")
  result$scope_facts <- stats::setNames(lapply(scope_fields,function(k) scope[[k]]),scope_fields)
  .scm_require(all(vapply(scope[scope_fields[1:3]],function(x) is.null(x)||.ec_bool(x),FALSE)))
  origin <- scope$origin_in_union
  dest <- scope$destination_in_union
  split <- scope$disaggregated
  cause <- scope$disclosure_basis
  role <- scope$actor_role
  if((identical(origin,FALSE) && identical(dest,FALSE)) || identical(split,FALSE) ||
     identical(cause,"internal_only") || identical(role,"other"))
    return(stop_at("NOT_APPLICABLE","OUTSIDE_ARTICLE_1_SCOPE"))
  roles <- c("transport_operator","transport_service_organiser","hub_operator","data_intermediary",
             "tool_developer","database_developer","conformity_assessment_body")
  reasons <- c("voluntary_commercial","contractual_commercial","union_law","national_law")
  if(!(isTRUE(origin)||isTRUE(dest)) || !isTRUE(split) || !text(cause) || !cause %in% reasons ||
     !text(role) || !role %in% roles) return(stop_at("UNDETERMINED","SCOPE_EVIDENCE_MISSING"))

  inv <- report$inventory
  if(!current(inv)) return(stop_at("UNDETERMINED","INVENTORY_EVIDENCE_MISSING"))
  result$inventory_evidence_id <- inv$id
  if(!text(inv$gwp_basis) || !text(inv$boundary)) return(stop_at("UNDETERMINED","INVENTORY_EVIDENCE_MISSING"))
  if(inv$boundary!="WTW") return(stop_at("BLOCK","EMISSION_BOUNDARY_MISMATCH"))
  transport <- kind=="freight_transport"
  distance <- inv$distance_basis
  if(!transport && !text(inv$hub_id)) return(stop_at("UNDETERMINED","HUB_ID_MISSING"))
  if(transport && !text(distance)) return(stop_at("UNDETERMINED","DISTANCE_BASIS_MISSING"))
  if(!length(inv$element_ids)) return(stop_at("UNDETERMINED","SERVICE_ELEMENTS_MISSING"))
  ids <- vapply(inv$element_ids,.p_id,"")
  .scm_require(!anyDuplicated(ids),"ERR_DUPLICATE_ID")
  rows <- .ec_named(elements)
  if(length(setdiff(names(rows),ids))) return(stop_at("BLOCK","UNDECLARED_SERVICE_ELEMENT"))
  result$activity_unit <- if(transport) "tkm" else "t"
  result$intensity_unit <- if(transport) "kgCO2e/tkm" else "kgCO2e/t"
  result$gwp_basis <- inv$gwp_basis
  result["distance_basis"] <- list(if(transport) distance else NULL)
  missing <- setdiff(ids,names(rows))
  valid <- movements <- leg_models <- list()
  has_leg <- FALSE
  for(key in names(rows)) {
    r <- rows[[key]]
    ev <- r$evidence
    fields <- c("activity_source","factor_source","gwp_basis","service_id","data_basis")
    if(!current(ev) || !all(vapply(ev[fields],text,FALSE))) {
      missing <- c(missing,key)
      next
    }
    if(ev$service_id!=service || ev$gwp_basis!=inv$gwp_basis) return(stop_at("BLOCK","SERVICE_EVIDENCE_MISMATCH"))
    .scm_require(ev$data_basis %in% c("primary","secondary","mixed"),"ERR_DATA_BASIS")
    leg <- isTRUE(r$kind %in% c("vehicle","intensity"))
    if(!transport && leg) return(stop_at("BLOCK","HUB_BOUNDARY_CONTAINS_TRANSPORT"))
    has_leg <- has_leg || leg
    amount <- if(leg) r$shipment_tkm else r$shipment_t
    if(is.null(amount)) {
      missing <- c(missing,key)
      next
    }
    amount <- .q_nonnegative(amount)
    if(leg) {
      if(!text(ev$distance_basis)) {
        missing <- c(missing,key)
        next
      }
      if(ev$distance_basis!=distance) return(stop_at("BLOCK","DISTANCE_BASIS_MISMATCH"))
      leg_id <- ev$leg_id
      if(!text(leg_id)) {
        missing <- c(missing,key)
        next
      }
      if(!is.null(movements[[leg_id]])) {
        if(.q_cmp(movements[[leg_id]],amount)!=0) return(stop_at("BLOCK","TRANSPORT_ACTIVITY_CONFLICT"))
        if("intensity" %in% c(r$kind,leg_models[[leg_id]])) return(stop_at("BLOCK","OVERLAPPING_LEG_MODEL"))
      }
      movements[[leg_id]] <- amount
      leg_models[[leg_id]] <- r$kind
    }
    if(!transport) {
      if(!text(ev$hub_id)) {
        missing <- c(missing,key)
        next
      }
      if(ev$hub_id!=inv$hub_id) return(stop_at("BLOCK","HUB_ID_MISMATCH"))
      movement <- ev$throughput_id
      if(!text(movement)) {
        missing <- c(missing,key)
        next
      }
      if(!is.null(movements[[movement]]) && .q_cmp(movements[[movement]],amount)!=0)
        return(stop_at("BLOCK","HUB_THROUGHPUT_CONFLICT"))
      movements[[movement]] <- amount
    }
    valid[[key]] <- r
    evidence <- c(ev[c("id","known_from","valid_from","activity_source","factor_source","data_basis")],
                  list(activity_id=r$activity_id,factor_id=r$factor_id,
                       allocated_freight_activity=.q_text(amount),freight_activity_unit=if(leg) "tkm" else "t"))
    if(leg) evidence$leg_id <- leg_id
    if(!transport) {
      evidence$throughput_id <- movement
      evidence$hub_id <- inv$hub_id
    }
    result$evidence[[key]] <- evidence
  }

  sums <- if(length(valid)) calculate(unname(valid),raw=TRUE) else list(subtotal=.q(0),missing=list(),elements=empty)
  if(identical(sums$status,"BLOCK")) return(stop_at("BLOCK",sums$code))
  missing <- unique(c(missing,unlist(sums$missing,use.names=FALSE)))
  result$known_kg_wtw <- .q_text(sums$subtotal)
  result$missing <- as.list(.p_sort(missing))
  result$elements <- sums$elements
  if(!isTRUE(inv$complete) || length(missing)) return(stop_at("UNDETERMINED","SERVICE_INVENTORY_INCOMPLETE"))
  if(transport && !has_leg) return(stop_at("BLOCK","TRANSPORT_ACTIVITY_ABSENT"))
  amount <- Reduce(.q_plus,movements,init=.q(0))
  result$service_total_kg_co2e <- .q_text(sums$subtotal)
  result$activity_quantity <- .q_text(amount)
  if(amount[1]==0) return(stop_at("UNDETERMINED","ZERO_SERVICE_ACTIVITY"))
  result$intensity <- .q_text(.q_div(sums$subtotal,amount))
  result
}
