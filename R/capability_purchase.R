# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

sourcing_qualify_lanes <- function(lanes, material, revision, required_day, known_at, end_user=NULL, upstream_capacity=NULL, detail=FALSE) {
  inp <- as.list(environment())
  .p_seed("sourcing.qualify_lanes", inp, function() {
    .p_check(.ec_bool(detail))
    due <- .p_day(required_day)
    known <- .p_day(known_at)
    if (!is.null(end_user)) .p_id(end_user)
    pools <- list()
    for (key in names(upstream_capacity)) {
      p <- upstream_capacity[[key]]
      if (.p_day(p$known_day)<=known) pools[[.p_id(key)]] <- .tariff_decimal(p$available)
    }
    accessible <- lapply(pools,function(p) .tariff_decimal(0))
    rows <- .p_named(lanes)
    result <- lapply(rows, function(r) {
      if (.p_day(r$known_day) > known) return(list(status="UNDETERMINED",available="0",reasons=list("not_yet_known")))
      valid <- .p_day(r$valid_from)
      ends <- if (is.null(r$valid_to)) Inf else .p_day(r$valid_to)
      .p_check(valid < ends)
      blocked <- missing <- character()
      if (!identical(r$material,material) || !identical(r$revision,revision)) blocked <- c(blocked,"item_or_revision")
      if (due < valid || due >= ends) blocked <- c(blocked,"validity")
      if (.p_day(r$arrival_day) > due) blocked <- c(blocked,"arrival")
      capacity <- .tariff_decimal(r$capacity)
      committed <- .tariff_decimal(r$committed)
      .p_check(.tariff_cmp(capacity,committed)>=0)
      amount <- .tariff_difference(capacity,committed)
      if (!any(amount$d)) blocked <- c(blocked,"exhausted_capacity")
      for (k in c("qualified","trade_clear","disposal_right")) {
        flag <- r[[k]]
        if (is.null(flag)) missing <- c(missing,k) else {
          .p_check(is.logical(flag) && length(flag) == 1L && !is.na(flag))
          if (!flag) blocked <- c(blocked,k)
        }
      }
      if (!is.null(end_user) || any(c("licensed_end_users","licence_required") %in% names(r))) {
        needed <- if ("licence_required" %in% names(r)) r$licence_required else TRUE
        .p_check(identical(needed,TRUE) || identical(needed,FALSE))
        if (needed) {
          if (is.null(end_user) || is.null(r$licensed_end_users)) missing <- c(missing,"end_user_scope")
          else if (!(end_user %in% vapply(r$licensed_end_users,.p_id,""))) blocked <- c(blocked,"end_user_scope")
        } else .p_check(!"licensed_end_users" %in% names(r))
      }
      pool <- r$upstream
      if (!is.null(upstream_capacity)) {
        if (is.null(pool) || !(pool %in% names(pools))) missing <- c(missing,"upstream_capacity")
        else {
          if (.tariff_cmp(amount,pools[[pool]])>0) amount <- pools[[pool]]
          if (!any(pools[[pool]]$d)) blocked <- c(blocked,"upstream_capacity")
        }
      }
      status <- if (length(blocked)) "BLOCK" else if (length(missing)) "UNDETERMINED" else "ELIGIBLE"
      if (!is.null(upstream_capacity) && status=="ELIGIBLE")
        accessible[[pool]] <<- .tariff_sum(accessible[[pool]],amount)
      out <- list(status=status,available=if (status=="ELIGIBLE") .tariff_text(amount) else "0",reasons=as.list(c(blocked,missing)))
      if (detail) {
        first <- max(valid,.p_day(r$arrival_day))
        out <- c(out,list(qualification_interval=list(valid_from=valid,valid_to=r$valid_to),
                     arrival_interval=if(first<ends) list(valid_from=first,valid_to=r$valid_to) else NULL))
      }
      out
    })
    out <- list(lanes=result)
    if (!is.null(upstream_capacity))
      out$joint_available <- stats::setNames(lapply(names(pools),function(k) .tariff_text(if (.tariff_cmp(pools[[k]],accessible[[k]])<0) pools[[k]] else accessible[[k]])),as.character(names(pools)))
    out
  })
}

sourcing_allocate <- function(demand=NULL, lanes=NULL, scenarios=NULL, shortage_cost=NULL, portfolio=NULL) {
  inp <- as.list(environment())
  .p_seed("sourcing.allocate",inp,function() {
    if(!is.null(portfolio)) {
      .p_check(all(vapply(list(demand,lanes,scenarios,shortage_cost),is.null,FALSE)),"ERR_SOURCING_PROFILE")
      return(.src_calendar(portfolio))
    }
    target <- .p_day(demand)
    penalty <- .q_nonnegative(shortage_cost)
    source <- .p_named(lanes)
    ids <- .p_sort(names(source))
    source <- source[ids]
    lots <- vapply(source,function(r) .p_day(r$multiple),0L)
    .p_check(all(lots>0))
    lower <- pmax(1,ceiling(vapply(source,function(r) .p_day(r$minimum_order),0L)/lots))
    committed <- vapply(source,function(r) if ("contract_minimum" %in% names(r)) .p_day(r$contract_minimum) else 0L,0L)
    lower <- pmax(lower,ceiling(committed/lots))
    upper <- vapply(source,function(r) .p_day(r$capacity),0L)%/%lots
    upper[!vapply(source,function(r) isTRUE(r$qualified),TRUE)] <- 0L
    blocked <- ids[committed>0 & upper<lower]
    if (length(blocked)) return(list(status="INFEASIBLE",code="ERR_CONTRACT_MINIMUM",lanes=as.list(blocked)))
    upper[upper<lower] <- 0L
    fixed <- lapply(source,function(r) .q_nonnegative(r$fixed_cost))
    unit <- lapply(source,function(r) .q_nonnegative(r$unit_cost))
    worlds <- .p_named(scenarios)
    weights <- lapply(worlds,function(r) .q_nonnegative(r$weight))
    .p_check(.q_cmp(Reduce(.q_plus,weights,init=.q(0)),.q(1))==0,"ERR_PROBABILITIES")
    fractions <- lapply(worlds,function(r) {
      .p_check(setequal(names(r$delivered_fraction),ids))
      f <- lapply(r$delivered_fraction[ids],.q_nonnegative)
      .p_check(all(vapply(f,function(x) .q_cmp(x,.q(1))<=0,TRUE)))
      f
    })
    evaluate <- function(qty) {
      spend <- Reduce(.q_plus,fixed[qty>0],init=.q(0))
      for (j in which(qty>0)) spend <- .q_plus(spend,.q_mul(.q(qty[j]),unit[[j]]))
      short <- lapply(fractions,function(f) {
        supplied <- Reduce(.q_plus,Map(function(x,w) .q_mul(.q(x),w),qty,f),init=.q(0))
        left <- .q_plus(.q(target),supplied,-1)
        if(left[1L]>0) left else .q(0)
      })
      risk <- Reduce(.q_plus,Map(.q_mul,weights,short),init=.q(0))
      list(qty=qty,spend=spend,short=short,risk=risk,cost=.q_plus(spend,.q_mul(risk,penalty)))
    }
    if (prod((committed==0)+pmax(0,upper-lower+1))<=100000) {
      choices <- lapply(seq_along(ids),function(i) c(if(committed[i]==0) 0,if(upper[i]>=lower[i]) seq.int(lower[i],upper[i])*lots[i]))
      best <- NULL
      visit <- function(i,qty) {
        if(i>length(ids)) {
          candidate <- evaluate(qty)
          if(is.null(best) || .q_cmp(candidate$cost,best$cost)<0) best <<- candidate
        } else for(q in choices[[i]]) visit(i+1L,c(qty,q))
      }
      visit(1L,numeric())
    } else {
      n <- length(ids)
      g <- length(worlds)
      decisions <- seq_len(n)
      active <- n+decisions
      slack <- 2L*n+seq_len(g)
      constraints <- matrix(0,2L*n+g,2L*n+g)
      constraints[cbind(decisions,decisions)] <- 1
      constraints[cbind(active,decisions)] <- 1
      constraints[cbind(decisions,active)] <- -upper
      constraints[cbind(active,active)] <- -lower
      objective <- c(Map(function(l,cost) .q_mul(.q(l),cost),lots,unit),fixed)
      rhs <- numeric(2L*n+g)
      lcm <- function(a,b) .p_limit((a/.p_gcd(a,b))*b)
      for (w in seq_len(g)) {
        delivered <- Map(function(lot,f) .q_mul(.q(lot),f),lots,fractions[[w]])
        scale <- Reduce(lcm,vapply(delivered,"[[",0,2L),init=1)
        constraints[slack[w],decisions] <- vapply(delivered,function(q) .p_limit(q[1L]*(scale/q[2L])),0)
        constraints[slack[w],slack[w]] <- 1
        rhs[slack[w]] <- .p_limit(target*scale)
        objective[[slack[w]]] <- .q_div(.q_mul(penalty,weights[[w]]),.q(scale))
      }
      denominator <- Reduce(lcm,vapply(objective,"[[",0,2L),init=1)
      coefs <- vapply(objective,function(q) .p_limit(q[1L]*(denominator/q[2L])),0)
      senses <- c(rep("<=",n),rep(">=",n+g))
      for (j in which(committed>0)) {
        force <- numeric(ncol(constraints))
        force[active[j]] <- 1
        constraints <- rbind(constraints,force)
        senses <- c(senses,"=")
        rhs <- c(rhs,1)
      }
      solution <- .c_lex_milp(coefs,constraints,senses,rhs,
                              active,c(decisions,slack),decisions,"ERR_SOURCING_INFEASIBLE")
      if(!is.null(solution$status)) return(solution)
      count <- solution$solution[decisions]
      .p_check(all(count>=0 & count<=upper & (count==0|count>=lower)),"ERR_SOLUTION_CHECK")
      best <- evaluate(lots*count)
      .p_check(.q_cmp(best$cost,.q_reduce(solution$objective,denominator))==0,"ERR_SOLUTION_CHECK")
    }
    list(orders=stats::setNames(as.list(best$qty),ids),purchase_cost=.q_text(best$spend),
         expected_shortage=.q_text(best$risk),scenario_shortages=lapply(best$short,.q_text),
         total_cost=.q_text(best$cost))
  })
}

sourcing_make_or_buy <- function(demand=NULL, make_capacity=NULL, buy_capacity=NULL, make_fixed=NULL, make_unit=NULL,
                                 buy_fixed=NULL, buy_unit=NULL, opportunity_per_unit="0", buy_qualified=TRUE, model=NULL) {
  inp <- as.list(environment())
  if(!is.null(model)) return(.scm_calculate("sourcing.make_or_buy",inp,{
    .scm_require(all(vapply(list(demand,make_capacity,buy_capacity,make_fixed,make_unit,buy_fixed,buy_unit),is.null,FALSE)))
    .scm_require(identical(opportunity_per_unit,"0")&&identical(buy_qualified,TRUE))
    .mb_compare(model)
  }))
  .p_seed("sourcing.make_or_buy",inp,function() {
    total <- .p_day(demand)
    cap <- .p_day(make_capacity)
    external <- .p_day(buy_capacity)
    .p_check(is.logical(buy_qualified) && length(buy_qualified)==1L && !is.na(buy_qualified))
    if (!buy_qualified) external <- 0L
    lo <- max(0,total-external)
    hi <- min(total,cap)
    if (lo>hi) return(list(status="INFEASIBLE",code="ERR_MAKE_BUY_CAPACITY"))
    fm <- .p_dec(make_fixed)
    vm <- .p_limit(.p_dec(make_unit)+.p_dec(opportunity_per_unit))
    fb <- .p_dec(buy_fixed)
    vb <- .p_dec(buy_unit)
    cost <- function(make) .p_limit((make>0)*fm + make*vm + (total-make>0)*fb + (total-make)*vb)
    # Within either mixed interval costs are linear; corners and their neighbours suffice.
    candidates <- sort(unique(c(lo,hi,max(lo,1L),min(hi,total-1L))))
    candidates <- candidates[candidates >= lo & candidates<=hi]
    make <- candidates[which.min(vapply(candidates,cost,0))]
    crossing <- if (vm != vb && buy_qualified) (fb-fm)/(vm-vb) else NA_real_
    list(make=make,buy=total-make,total_cost=.p_txt(cost(make)),pure_make_cost=if (hi==total) .p_txt(cost(total)),
         pure_cost_crossing_feasibility=.mb_crossing(cap,external,buy_qualified,fb-fm,vm-vb),
         pure_buy_cost=if (lo==0) .p_txt(cost(0)),pure_cost_crossing_qty=if (!is.na(crossing) && crossing>=0) .scm_text(crossing))
  })
}

procurement_should_cost <- function(materials, processes, lot_size, setup_cost, overhead_rate,
                                    profit_rate, profit_basis = "markup", quoted_unit_price = NULL, scenarios=NULL) {
  args <- as.list(environment())
  inputs <- args[setdiff(names(args),"scenarios")]
  .scm_calculate("procurement.should_cost",args,if(!is.null(scenarios)) .pc_corridor(inputs,scenarios) else do.call(.pc_point,inputs))
}

.pc_point <- function(materials, processes, lot_size, setup_cost, overhead_rate,
                      profit_rate, profit_basis="markup", quoted_unit_price=NULL, exact=FALSE) {
    lot <- .q_nonnegative(lot_size)
    margin <- .q_nonnegative(profit_rate)
    .scm_require(lot[1L]>0 && profit_basis %in% c("markup","margin") &&
                   (profit_basis!="margin" || margin[1L]<margin[2L]))
    material <- .q(0)
    processing <- .q(0)
    allowances <- .mb_empty()
    for(r in .p_named(materials)) {
      explicit <- any(c("scrap","scrap_mode","scrap_basis") %in% names(r))
      y <- .q_nonnegative(if(explicit) .mb_value(r$yield,1) else r$yield)
      .scm_require(y[1]>0 && y[1]<=y[2])
      good <- .q_nonnegative(r$good_qty);gross <- .m_div(good,y)
      if(explicit) {
        mode <- r$scrap_mode;rate <- .q_nonnegative(r$scrap)
        .scm_require(mode %in% c("additive","loss") && (mode!="loss" || .m_cmp(rate,.q(1))<0),"ERR_SCRAP_MODE")
        factor <- if(mode=="loss") .m_div(.q(1),.m_plus(.q(1),rate,-1)) else .m_plus(.q(1),rate)
        basis <- .mb_value(r$scrap_basis,"same_loss");.scm_require(basis %in% c("same_loss","independent"),"ERR_SCRAP_BASIS")
        if(basis=="independent") gross <- .m_mul(gross,factor)
        else if(rate[1]>0) {
          .scm_require(.m_cmp(y,.q(1))==0||.m_cmp(.m_mul(y,factor),.q(1))==0,"ERR_SCRAP_YIELD_CONFLICT")
          gross <- .m_mul(good,factor)
        }
      }
      cost <- .m_mul(gross,.q_nonnegative(r$unit_cost));material <- .m_plus(material,cost)
      if(explicit) allowances[[r$id]] <- list(good_qty=.m_text(good),gross_qty=.m_text(gross),cost=.m_text(cost),scrap_mode=mode,scrap_basis=basis,scrap=.m_text(rate))
    }
    energy <- list()
    unknown <- character()
    for (r in .p_named(processes)) {
      hours <- .q_nonnegative(r$time)
      processing <- .m_plus(processing,.m_mul(hours,.q_nonnegative(r$rate)))
      if ("energy" %in% names(r)) {
        meter <- r$energy
        units <- .m_mul(hours,.q_nonnegative(meter$kwh_per_hour))
        amount <- .m_mul(units,.q_nonnegative(meter$price_per_kwh))
        flag <- meter$included_in_rate
        .scm_require(is.null(flag) || identical(flag,TRUE) || identical(flag,FALSE))
        if (is.null(flag) && .m_sign(amount)>0) unknown <- c(unknown,r$id)
        extra <- if(isTRUE(flag)) .q(0) else amount
        processing <- .m_plus(processing,extra)
        energy[[r$id]] <- list(kwh=.m_text(units),additional_cost=.m_text(extra))
      }
    }
    setup <- .m_div(.q_nonnegative(setup_cost),lot)
    direct <- Reduce(.m_plus,list(material,processing,setup))
    overhead <- .m_mul(direct,.q_nonnegative(overhead_rate))
    cost <- .m_plus(direct,overhead)
    price <- if (profit_basis=="markup") .m_mul(cost,.m_plus(.q(1),margin)) else .m_div(cost,.m_plus(.q(1),margin,-1))
    if (length(unknown)) list(status="UNDETERMINED",code="ERR_ENERGY_INCLUSION",unresolved=as.list(.p_sort(unknown)))
    else {
      out <- lapply(list(material=material,process=processing,setup=setup,overhead=overhead,cost=cost,price=price),.m_text)
      if (!is.null(quoted_unit_price)) {
        quote <- .q_nonnegative(quoted_unit_price)
        diff <- .m_plus(quote,price,-1)
        out$quote_comparison <- list(quoted_unit_price=.m_text(quote), deviation=.m_text(diff),
          position=if(.m_sign(diff)<0) "BELOW" else if(.m_sign(diff)>0) "ABOVE" else "AT_MODEL",
          review_below_model=.m_sign(diff)<0)
      }
      if(length(allowances)) out$material_allowances <- allowances
      if(length(energy)) out$energy_by_process <- energy
      if(exact) out$.exact_price <- price
      out
    }
}

procurement_negotiate <- function(round_number, offer, eligible_terms, target, walk_away,
                                 approval_limit, concession_curve, deadline, known_at, event_id=NULL, processed_events=list(), authorization=NULL) {
  inp <- as.list(environment())
  .p_seed("procurement.negotiate",inp,function() {
    i <- .p_day(round_number)
    end <- .p_day(deadline)
    now <- .p_day(known_at)
    price <- .q_nonnegative(offer)
    aim <- .q_nonnegative(target)
    maxprice <- .q_nonnegative(walk_away)
    approval <- .q_nonnegative(approval_limit)
    curve <- lapply(concession_curve,.q_nonnegative)
    .p_check(length(curve)>0L && .q_cmp(aim,maxprice)<=0)
    last <- .q(0)
    for(fraction in curve) {
      .p_check(.q_cmp(fraction,last)>=0 && .q_cmp(fraction,.q(1))<=0)
      last <- fraction
    }
    .p_check(is.null(eligible_terms) || (is.logical(eligible_terms) && length(eligible_terms)==1 && !is.na(eligible_terms)))
    out <- function(action,reason,proposal=NULL) {
      result <- list(action=action,reason=reason,proposal=proposal,next_round=i+as.integer(action=="COUNTER"))
      if(!is.null(authorization)) .pc_authority(result,authorization) else result
    }
    if (!is.null(event_id) || length(processed_events)) {
      key <- .p_id(event_id)
      visible <- .p_named(Filter(function(r) .p_day(r$known_day)<=now,processed_events))
      old <- visible[[key]]
      if (!is.null(old)) {
        .p_check("eligible_terms" %in% names(old) && .q_cmp(.q_nonnegative(old$offer),price)==0 &&
                 identical(old$eligible_terms,eligible_terms) && identical(.scm_canonical(old$authorization),.scm_canonical(authorization)),"ERR_EVENT_CONFLICT")
        return(out("NO_ACTION","already_processed"))
      }
    }
    if (now>end || i>=length(curve)) return(out("STOP","deadline_or_round_limit"))
    if (!isTRUE(eligible_terms)) return(out("ESCALATE","terms_require_review"))
    ceiling <- .q_plus(aim,.q_mul(curve[[i+1L]],.q_plus(maxprice,aim,-1)))
    if (.q_cmp(price,ceiling)<=0) {
      if (.q_cmp(price,approval)<=0) out("ACCEPT","eligible_offer",.q_text(price)) else out("ESCALATE","approval_limit",.q_text(price))
    } else if (i+1==length(curve)) out("STOP","final_round_above_ceiling")
    else if (.q_cmp(ceiling,approval)>0) out("ESCALATE","approval_limit")
    else out("COUNTER","policy_concession",.q_text(ceiling))
  })
}
