# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.car_current <- function(record,as_of,known_at) {
  within <- function(start,end,at) {
    if(is.null(start)) return(FALSE)
    lo <- .scm_day(start)
    if(is.null(end)) return(at>=lo)
    hi <- .scm_day(end)
    .p_check(lo<hi,"ERR_CARBON_VALIDITY")
    lo<=at && at<hi
  }
  within(record$valid_from,record$valid_to,as_of) && within(record$known_from,record$known_to,known_at)
}
.car_version <- function(candidates,as_of,known_at) {
  if(is.null(candidates)) return(NULL)
  if(!is.null(names(candidates))) candidates <- list(candidates)
  valid <- Filter(function(r) .car_current(r,as_of,known_at),candidates)
  .p_check(length(valid)<=1L,"ERR_AMBIGUOUS_CARBON_EVIDENCE")
  if(length(valid)) valid[[1L]]
}
.car_present <- function(x) is.character(x) && length(x)==1L && !is.na(x) && nzchar(trimws(x))
.car_profile <- function(profile,as_of,known_at) {
  .car_present(profile$id) && .car_present(profile$version) && .car_present(profile$source) &&
    !is.null(as_of) && !is.null(known_at) && .car_current(profile,.scm_day(as_of),.scm_day(known_at))
}
.car_status <- function() list(status="REVIEW",code="CARBON_PROFILE_NOT_APPLICABLE")
.car_empty <- function() stats::setNames(list(),character())
.car_get <- function(x,k,default=NULL) if(is.null(x[[k]])) default else x[[k]]
.car_ids <- function(x) {
  ids <- vapply(x,.p_id,"")
  .p_check(!anyDuplicated(ids),"ERR_CARBON_COVERAGE")
  unname(ids)
}
.car_frac <- function(v) {
  x <- .q_nonnegative(v)
  .p_check(.q_cmp(x,.q(1))<=0,"ERR_CARBON_SHARE")
  x
}
.car_sum <- function(x) Reduce(.q_plus,x,init=.q(0))
.car_texts <- function(x) stats::setNames(lapply(x[.p_sort(names(x))],.q_text),.p_sort(names(x)))
.car_parents <- function(rows) {
  parents <- .car_empty()
  for (key in names(rows)) for (child in .car_ids(rows[[key]]$includes)) {
    .p_check(child %in% names(rows) && is.null(parents[[child]]),"ERR_CARBON_COVERAGE")
    parents[[child]] <- key
  }
  for (k in names(rows)) {
    path <- character()
    while (!is.null(parents[[k]])) {
      .p_check(!k %in% path,"ERR_CARBON_CYCLE")
      path <- c(path,k)
      k <- parents[[k]]
    }
  }
  parents
}
.car_block <- function(code) {
  stop(structure(list(message=code,call=NULL,code=code),class=c("scm_carbon_block","error","condition")))
}
.car_uom <- function(unit) {
  key <- toupper(.p_id(unit))
  conversion <- list(mass=c(G=".001",KG="1",T="1000"),energy=c(WH=".001",KWH="1",MWH="1000",MJ="1"),
                     volume=c(ML=".001",L="1",M3="1000"),length=c(M=".001",KM="1"))
  for (dimension in names(conversion)) if (key %in% names(conversion[[dimension]])) {
    scale <- conversion[[dimension]][[key]]
    factor <- if(key=="MJ") .q_div(.q(1),.q("3.6")) else .q(sub("^[.]","0.",scale))
    return(list(dimension=dimension,factor=factor))
  }
  list(dimension=key,factor=.q(1))
}

.car_product <- function(activities,required_segments,functional_units,profile,as_of,known_at) {
  units <- .q(functional_units)
  .p_check(units[1L]>0)
  .p_id(profile$functional_unit)
  .p_id(profile$gwp_basis)
  if(.car_get(profile,"gwp_horizon",100)!=100L) return(list(status="BLOCK",code="GWP_HORIZON_MISMATCH"))
  rows <- .p_named(activities)
  tree <- .p_map(profile$boundary,.car_ids)
  cache <- .car_empty()
  leaves <- function(k,path=character()) {
    if(!is.null(cache[[k]])) return(cache[[k]])
    .p_check(!k %in% path,"ERR_CARBON_CYCLE")
    children <- tree[[k]]
    result <- if(length(children)) unlist(lapply(children,leaves,path=c(path,k)),use.names=FALSE) else k
    .p_check(!anyDuplicated(result),"ERR_CARBON_COVERAGE")
    cache[[k]] <<- result
    result
  }
  for (key in names(tree)) leaves(key)
  target <- unique(unlist(lapply(.car_ids(required_segments),leaves),use.names=FALSE))
  .p_check(length(target)>0L,"ERR_CARBON_COVERAGE")
  coverage <- lapply(rows,function(r) leaves(.p_id(r$segment)))
  includes <- lapply(rows,function(r) list(includes=list()))
  for (id in names(rows)) {
    parent <- rows[[id]]$included_in
    if(!is.null(parent)) {
      .p_check(parent %in% names(rows) && all(coverage[[id]] %in% coverage[[parent]]),"ERR_CARBON_COVERAGE")
      includes[[parent]]$includes <- c(includes[[parent]]$includes,id)
    }
  }
  parents <- .car_parents(includes)
  phases <- segments <- sources <- .car_empty()
  as_of <- .scm_day(as_of)
  known_at <- .scm_day(known_at)
  factor <- function(key,unit) {
    record <- if(length(key)) .car_version(profile$factors[[key]],as_of,known_at)
    if(is.null(record$value) || !.car_present(record$source) || !.car_present(record$unit) || !.car_present(record$gwp_basis)) return(NULL)
    if (.car_get(record,"gwp_horizon",100)!=100 || !identical(record$gwp_basis,profile$gwp_basis)) .car_block("GWP_BASIS_MISMATCH")
    src <- .car_uom(unit)
    dst <- .car_uom(record$unit)
    if(src$dimension!=dst$dimension) .car_block("INCOMPATIBLE_ACTIVITY_UNIT")
    value <- .q_mul(.q_nonnegative(record$value),.q_div(src$factor,dst$factor))
    if(!is.null(record$gas)) {
      g <- .car_version(profile$gwp_factors[[record$gas]],as_of,known_at)
      if(is.null(g$value) || !.car_present(g$source)) return(NULL)
      if(.car_get(g,"gwp_horizon",100)!=100 || !identical(g$gwp_basis,profile$gwp_basis)) .car_block("GWP_BASIS_MISMATCH")
      value <- .q_mul(value,.q_nonnegative(g$value))
      sources[[paste0("gwp:",record$gas)]] <<- g$source
    }
    sources[[key]] <<- record$source
    value
  }
  complete <- booked <- character()
  displaced <- .q(0)
  for (key in .p_sort(names(rows))) {
    r <- rows[[key]]
    span <- coverage[[key]]
    .p_check(all(span %in% target),"ERR_CARBON_COVERAGE")
    if(key %in% names(parents)) next
    if(any(span %in% booked)) .car_block("OVERLAPPING_BOUNDARY")
    booked <- c(booked,span)
    if(is.null(r$activity) || is.null(r$unit)) next
    share <- .car_frac(.car_get(r,"allocation",1))
    yield <- .car_frac(.car_get(r,"yield",1))
    .p_check(yield[1L]>0,"ERR_CARBON_YIELD")
    if(!is.null(r$allocation_basis)) {
      a <- r$allocation_basis
      amounts <- .p_map(a$outputs,.q_nonnegative)
      sum <- .car_sum(amounts)
      .p_check(a$method %in% c("physical","economic") && a$product %in% names(amounts) &&
               sum[1L]>0 && !"allocation" %in% names(r),"ERR_CARBON_ALLOCATION")
      share <- .q_div(amounts[[a$product]],sum)
    }
    q <- .q_div(.q_mul(.q_nonnegative(r$activity),share),yield)
    if(identical(r$kind,"material_cycle")) {
      .p_check(.q_cmp(yield,.q(1))==0,"ERR_CARBON_YIELD")
      method <- profile$recycling_method
      .p_check(method %in% c("recycled_content","closed_loop"),"ERR_RECYCLING_METHOD")
      recycled <- .car_frac(r$recycled_fraction)
      recovered <- .car_frac(r$recovered_fraction)
      if(method=="closed_loop" && recovered[1L]>0 && !isTRUE(r$equivalent_quality)) .car_block("UNQUALIFIED_CLOSED_LOOP")
      loads <- list(if(method=="closed_loop") q else .q_mul(q,.q_plus(.q(1),recycled,-1)),
                    .q_mul(q,if(method=="closed_loop") recovered else recycled),.q_mul(q,.q_plus(.q(1),recovered,-1)))
      rates <- Map(function(k,qty) if(qty[1L]>0) factor(r[[k]],r$unit) else .q(0),
                   c("virgin_factor","recycled_factor","disposal_factor"),loads)
      if(any(vapply(rates,is.null,TRUE))) next
      parts <- Map(.q_mul,loads,rates)
      acquisition <- parts[[1L]]
      end <- parts[[3L]]
      credit <- .q(0)
      if(method=="recycled_content") acquisition <- .q_plus(acquisition,parts[[2L]]) else {
        end <- .q_plus(end,parts[[2L]])
        credit <- .q_mul(.q_mul(q,recovered),rates[[1L]])
      }
      phases$material_acquisition <- .q_plus(.car_get(phases,"material_acquisition",.q(0)),acquisition)
      phases$end_of_life <- .q_plus(.car_get(phases,"end_of_life",.q(0)),end)
      displaced <- .q_plus(displaced,credit)
      segments[[r$segment]] <- .q_plus(.q_plus(acquisition,end),credit,-1)
    } else {
      rate <- factor(r$factor_id,r$unit)
      if(is.null(rate)) next
      amount <- .q_mul(q,rate)
      phase <- .p_id(r$phase)
      phases[[phase]] <- .q_plus(.car_get(phases,phase,.q(0)),amount)
      segments[[r$segment]] <- amount
    }
    complete <- c(complete,span)
  }
  missing <- .p_sort(setdiff(target,complete))
  gross <- .car_sum(phases)
  net <- .q_plus(gross,displaced,-1)
  list(status=if(length(missing)) "PARTIAL" else "OK",kg_co2e=.q_text(net),
       per_unit=if(!length(missing)) .q_text(.q_div(net,units)),missing_segments=as.list(missing),
       segments=.car_texts(segments),phases=.car_texts(phases),gross_kg_co2e=.q_text(gross),
       displaced_kg_co2e=.q_text(displaced),included_in=parents,factor_sources=sources)
}

.car_classify <- function(r,entity,field) {
  controller <- r[[field]]
  kind <- r$kind
  eq <- function(x,y) !is.null(x) && identical(x,y)
  if(is.null(kind)) return(NULL)
  if(kind=="upstream_energy") return(if(eq(r$purchaser,entity)) "SCOPE_3_3")
  if(kind %in% c("transport","storage","combustion","fugitive","purchased_energy","leased_asset")) {
    if(is.null(controller)) return(NULL)
    if(eq(controller,entity)) {
      if(eq(r$component,"upstream_energy")) return(if(eq(r$purchaser,entity)) "SCOPE_3_3")
      if(kind %in% c("combustion","fugitive")) return("SCOPE_1")
      if(kind!="purchased_energy" && eq(r$energy,"fuel")) return("SCOPE_1")
      if(length(r$energy) && r$energy %in% c("purchased_electricity","purchased_heat","purchased_steam","purchased_cooling"))
        return("SCOPE_2")
    } else if (kind=="leased_asset") {
      if(eq(r$lessee,entity)) return("SCOPE_3_8")
      if(eq(r$lessor,entity)) return("SCOPE_3_13")
    } else if(kind %in% c("transport","storage")) {
      if(eq(r$flow,"tier1_to_company") && eq(r$cargo_type,"purchased_energy")) return("SCOPE_3_3")
      if(eq(r$flow,"tier1_to_company")) return("SCOPE_3_4")
      if(eq(r$purchaser,entity) && length(r$flow) && r$flow %in% c("upstream_before_tier1","interfacility","outbound"))
        return("SCOPE_3_4")
      if(eq(r$flow,"upstream_before_tier1") && !is.null(r$purchaser)) return("SCOPE_3_1")
      if(eq(r$flow,"outbound") && eq(r$purchaser,r$customer) && isTRUE(r$title_transferred)) return("SCOPE_3_9")
    }
    return(NULL)
  }
  roles <- list(purchased_goods=c("purchaser","1"),capital_goods=c("purchaser","2"),
                waste_operations=c("generator","5"),business_travel=c("employer","6"),commuting=c("employer","7"),
                processing_sold=c("seller","10"),use_sold=c("seller","11"),end_of_life_sold=c("seller","12"),
                franchise=c("franchisor","14"),investment=c("investor","15"))
  role <- roles[[kind]]
  if(is.null(role) || !eq(r[[role[1L]]],entity)) return(NULL)
  if(kind %in% c("business_travel","commuting","waste_operations","franchise","investment") &&
     (is.null(controller) || eq(controller,entity))) return(NULL)
  paste0("SCOPE_3_",role[2L])
}

.car_corporate <- function(activities,profile,as_of,known_at) {
  entity <- .p_id(profile$entity)
  if(is.null(profile$consolidation) || !profile$consolidation %in% c("operational_control","financial_control"))
    return(list(status="REVIEW",code="ORGANISATIONAL_BOUNDARY_UNQUALIFIED"))
  rows <- .p_named(activities)
  parents <- .car_parents(rows)
  roots <- stats::setNames(vapply(names(rows),function(k) {
    while(!is.null(parents[[k]])) k <- parents[[k]]
    k
  },""),names(rows))
  field <- if(profile$consolidation=="operational_control") "control_entity" else "financial_control_entity"
  categories <- lapply(rows,function(r) {
    facts <- r
    if("role_versions" %in% names(r)) {
      facts <- .car_version(r$role_versions,.scm_day(as_of),.scm_day(known_at))
      if(!.car_present(facts$source)) return(NULL)
      facts$kind <- r$kind
    }
    .car_classify(facts,entity,field)
  })
  unknown <- .p_sort(names(rows)[vapply(names(rows),function(k) is.null(categories[[k]]) || is.null(rows[[k]]$kg_co2e),TRUE)])
  withheld <- .p_sort(names(roots)[roots %in% roots[unknown]])
  totals <- entries <- .car_empty()
  for (k in .p_sort(setdiff(names(rows),withheld))) {
    r <- rows[[k]]
    gross <- .q_nonnegative(r$kg_co2e)
    included <- .car_sum(lapply(.car_ids(r$includes),function(child) .q_nonnegative(rows[[child]]$kg_co2e)))
    value <- .q_plus(gross,included,-1)
    if(value[1L]<0) return(list(status="BLOCK",code="INCLUSIONS_EXCEED_TOTAL"))
    category <- categories[[k]]
    totals[[category]] <- .q_plus(.car_get(totals,category,.q(0)),value)
    entries[[k]] <- list(category=category,gross_kg_co2e=.q_text(gross),kg_co2e=.q_text(value))
  }
  list(status=if(length(unknown)) "REVIEW" else "OK",categories=.car_texts(totals),unknown=as.list(unknown),
       entries=entries,withheld=as.list(withheld),total_kg_co2e=.q_text(.car_sum(totals)))
}

.car_compare <- function(plans,baseline,shadow,profile) {
  rows <- .p_named(plans)
  .p_check(baseline %in% names(rows))
  price <- .q_nonnegative(shadow)
  target <- .p_map(profile$fulfilled,.q_nonnegative)
  .p_check(length(target)>0 && any(vapply(target,function(x) x[1L]>0,TRUE)) &&
           .p_day(profile$horizon)>0L,"ERR_SERVICE_BOUNDARY")
  fields <- c("functional_unit","currency","system_boundary","gwp_basis")
  for (field in fields) .p_id(profile[[field]])
  minimum <- .car_frac(profile$quality_min)
  qualified <- excluded <- .car_empty()
  for(k in .p_sort(names(rows))) {
    r <- rows[[k]]
    reasons <- character()
    for(f in fields) if(!identical(r[[f]],profile[[f]])) reasons <- c(reasons,f)
    if(is.null(r$horizon) || r$horizon!=profile$horizon) reasons <- c(reasons,"horizon")
    supplied <- .p_map(r$fulfilled,.q_nonnegative)
    if(!setequal(names(supplied),names(target)) ||
       !all(vapply(names(target),function(i) .q_cmp(target[[i]],supplied[[i]])==0,TRUE))) reasons <- c(reasons,"fulfilled")
    if(!isTRUE(r$complete)) reasons <- c(reasons,"complete")
    if(is.null(r$quality) || .q_cmp(.car_frac(r$quality),minimum)<0) reasons <- c(reasons,"quality")
    amount <- if(!is.null(r$kg_co2e)) .q_nonnegative(r$kg_co2e)
    if("components" %in% names(r)) {
      total <- .q(0)
      coverage <- character()
      for(part in .p_named(r$components)) {
        span <- .car_ids(part$covers)
        if(!length(span) || any(span %in% coverage)) reasons <- c(reasons,"overlap")
        coverage <- union(coverage,span)
        if(is.null(part$kg_co2e)) reasons <- c(reasons,"kg_co2e") else total <- .q_plus(total,.q_nonnegative(part$kg_co2e))
      }
      if(!length(coverage) || (length(profile$required_processes) &&
          !setequal(coverage,.car_ids(profile$required_processes)))) reasons <- c(reasons,"coverage")
      if(!is.null(amount) && .q_cmp(amount,total)!=0) reasons <- c(reasons,"component_total")
      amount <- total
    } else if(length(profile$required_processes)) reasons <- c(reasons,"coverage")
    if(is.null(amount)) reasons <- c(reasons,"kg_co2e")
    if(is.null(r$cost) || is.null(r$actual_carbon_cost_included)) reasons <- c(reasons,"cost")
    if(length(reasons)) { excluded[[k]] <- as.list(.p_sort(unique(reasons))); next }
    cost <- .q_nonnegative(r$cost)
    actual <- .q_nonnegative(r$actual_carbon_cost_included)
    .p_check(.q_cmp(actual,cost)<=0,"ERR_CARBON_COST")
    qualified[[k]] <- list(ghg=amount,cost=cost,actual=actual)
  }
  comparisons <- .car_empty()
  front <- character()
  b <- qualified[[baseline]]
  if(!is.null(b)) for(k in names(qualified)) {
    v <- qualified[[k]]
    delta <- .q_plus(v$ghg,b$ghg,-1)
    cost <- .q_plus(v$cost,b$cost,-1)
    actual <- .q_plus(v$actual,b$actual,-1)
    crossing <- if(delta[1L]!=0) .q_div(.q_mul(.q(-1000),cost),delta)
    comparisons[[k]] <- list(kg_co2e_delta=.q_text(delta),cost_delta=.q_text(cost),
       actual_carbon_cost_delta=.q_text(actual),shadow_cost_delta=.q_text(.q_div(.q_mul(delta,price),.q(1000))),
       break_even_shadow_price_per_tonne=if(!is.null(crossing) && crossing[1L]>=0) .q_text(crossing))
    dominated <- any(vapply(qualified,function(w) {
      a <- .q_cmp(w$ghg,v$ghg)
      d <- .q_cmp(w$cost,v$cost)
      a<=0 && d<=0 && (a<0 || d<0)
    },TRUE))
    if(!dominated) front <- c(front,k)
  }
  list(status=if(length(excluded)) "PARTIAL" else "OK",excluded=as.list(.p_sort(names(excluded))),
       exclusion_reasons=excluded,comparisons=comparisons,front=as.list(.p_sort(front)))
}
