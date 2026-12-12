# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

inventory_policy <- function(demand,opening_lots,receipts,policy,parameters,lead_times,
                             shortage_mode="backorder",issuing="fefo",review_days=NULL,shelf_life=NULL) {
  inp <- as.list(environment())
  .p_seed("inventory.policy",inp,function() {
    .p_check(policy %in% c("sQ","sS","RS") && issuing %in% c("fefo","fifo") &&
               shortage_mode %in% c("backorder","lost_sales"))
    gross <- .c_vec(demand)
    n <- length(gross)
    lead <- .c_vec(lead_times,n,TRUE,.p_day)
    .p_check(all(lead>=1L))
    review <- if (is.null(review_days)) seq_len(n)-1L else vapply(review_days,.p_day,0L)
    life <- if (is.null(shelf_life)) Inf else .p_day(shelf_life)
    .p_check(life>0)
    period <- if (policy=="RS") .p_day(parameters$review_period) else 1L
    reorder <- if (policy=="RS") Inf else .p_dec(parameters$reorder_point)
    qty <- if (policy=="sQ") .p_dec(parameters$order_qty) else 0
    target <- if (policy=="sQ") 0 else .p_dec(parameters$order_up_to)
    .p_check(period>0L && (policy!="sQ" || qty>0) && (policy!="sS" || target>=reorder))
    parse <- function(r,day) {
      .p_check("expiry_day" %in% names(r) && is.logical(r$disposal_right) && length(r$disposal_right)==1L && !is.na(r$disposal_right))
      list(day=day,qty=.p_dec(r$qty),right=r$disposal_right,expiry=if (is.null(r$expiry_day)) Inf else .p_day(r$expiry_day))
    }
    stock <- lapply(.p_named(opening_lots),parse,day=-1)
    pipeline <- lapply(.p_named(receipts),function(r) parse(r,.p_day(r$day)))
    .p_check(!length(intersect(names(stock),names(pipeline))))
    reserved <- union(names(stock),names(pipeline))
    issue <- function(need) {
      day <- vapply(stock,"[[",0,"day")
      exp <- vapply(stock,"[[",0,"expiry")
      ids <- names(stock)
      priority <- if (issuing=="fefo") order(exp,day,ids,method="radix") else order(day,ids,method="radix")
      left <- need
      for (id in ids[priority]) {
        if (stock[[id]]$right && left>0) {
          use <- min(left,stock[[id]]$qty)
          stock[[id]]$qty <<- stock[[id]]$qty-use
          left <- left-use
        }
      }
      need-left
    }
    backlog <- 0
    orders <- trace <- list()
    for (t in seq_len(n)-1L) {
      arrived <- names(Filter(function(l) l$day==t,pipeline))
      if (length(arrived)) {
        stock <- c(stock,pipeline[arrived])
        pipeline[arrived] <- NULL
      }
      expired <- 0
      for (id in names(stock)) if (stock[[id]]$expiry <= t) {
        if (stock[[id]]$right) expired <- .p_limit(expired+stock[[id]]$qty)
        stock[[id]] <- NULL
      }
      backlog <- backlog-issue(backlog)
      d <- gross[t+1L]
      immediate <- issue(d)
      missing <- d-immediate
      if (shortage_mode=="backorder") backlog <- .p_limit(backlog+missing)
      lost <- if (shortage_mode=="lost_sales") missing else 0
      onhand <- .p_limit(sum(vapply(stock,function(l) if (l$right) l$qty else 0,0)))
      onorder <- .p_limit(sum(vapply(pipeline,function(l) if (l$right && l$day<l$expiry) l$qty else 0,0)))
      position <- .p_limit(onhand+onorder-backlog)
      ordered <- 0
      if (t %in% review && t %% period==0 && position<=reorder)
        ordered <- if (policy=="sQ") qty else max(0,target-position)
      if (ordered>0) {
        id <- paste0("POLICY-",t)
        .p_check(!id %in% reserved,"ERR_LOT_ID_COLLISION")
        reserved <- c(reserved,id)
        arrives <- t+lead[t+1L]
        pipeline[[id]] <- list(day=arrives,qty=ordered,right=TRUE,expiry=arrives+life)
        orders[[length(orders)+1L]] <- list(day=t,arrival_day=arrives,qty=.p_txt(ordered))
      }
      fields <- lapply(list(demand=d,immediate=immediate,backlog=backlog,lost_sales=lost,expired=expired,
                            on_hand=onhand,on_order=onorder+ordered,inventory_position=position+ordered,ordered=ordered),.p_txt)
      trace[[length(trace)+1L]] <- c(list(day=t),fields)
    }
    result <- list(trace=trace,orders=orders,ending_lots=.c_positive_map(lapply(stock,"[[","qty")))
    if ("cost_rates" %in% names(parameters)) {
      rates <- parameters$cost_rates
      fields <- c(holding="on_hand",backorder="backlog",lost_sale="lost_sales",expiry="expired")
      sum_field <- function(records,key) Reduce(.q_plus,lapply(records,function(r) .q(r[[key]])),init=.q(0))
      bases <- c(list(order=.q(length(orders)),purchase=sum_field(orders,"qty")),
                 lapply(fields,function(key) sum_field(trace,key)))
      .p_check(is.list(rates) && (!length(rates) || !is.null(names(rates))) &&
               all(names(rates) %in% names(bases)) && !anyDuplicated(names(rates)),"ERR_POLICY_COST_RATE")
      cost <- lapply(names(bases),function(k)
        .q_mul(bases[[k]],if (is.null(rates[[k]])) .q(0) else .q_nonnegative(rates[[k]])))
      names(cost) <- names(bases)
      cost$total <- Reduce(.q_plus,cost,init=.q(0))
      result$costs <- lapply(cost,.q_text)
    }
    result
  })
}

inventory_service_metrics <- function(trace,cycle_ends,cycle_detail=FALSE) {
  inp <- as.list(environment())
  .p_seed("inventory.service_metrics",inp,function() {
    .p_check(.ec_bool(cycle_detail))
    ticks <- vapply(trace,function(r) .p_day(r$day),0L)
    ends <- vapply(cycle_ends,.p_day,0L)
    .p_check(!is.unsorted(ticks,strictly=TRUE) && !is.unsorted(ends,strictly=TRUE) && all(ends %in% ticks))
    qty <- immediate <- ok <- closed_shortage <- 0
    failed <- FALSE
    for (r in trace) {
      d <- .p_dec(r$demand)
      served <- .p_dec(r$immediate)
      .p_check(served<=d)
      qty <- .p_limit(qty+d)
      immediate <- .p_limit(immediate+served)
      failed <- failed || served<d
      if (r$day %in% ends) {
        closed_shortage <- qty-immediate
        ok <- ok+as.integer(!failed)
        failed <- FALSE
      }
    }
    result <- list(fill_rate=if(qty>0) .scm_text(immediate/qty),cycle_service=if(length(ends)) .scm_text(ok/length(ends)),
         complete_cycles=length(ends),total_demand=.p_txt(qty),immediate_qty=.p_txt(immediate))
    if (cycle_detail) {
      result$open_cycle_days <- as.list(ticks[ticks > if (length(ends)) max(ends) else -1])
      result$shortage_free_complete_cycles <- ok
      result$complete_cycle_shortage <- .p_txt(closed_shortage)
      result["expected_shortage"] <- list(if(length(ends)) .scm_text(closed_shortage/1e6/length(ends)))
      result$estimator <- "empirical_mean_per_completed_cycle"
    }
    result
  })
}

inventory_discount_lot <- function(annual_demand,order_cost,holding_rate,price_tiers,model,moq,multiple,max_qty,capital_detail=FALSE) {
  inp <- as.list(environment())
  .p_seed("inventory.discount_lot",inp,function() {
    .p_check(.ec_bool(capital_detail))
    d <- .q_nonnegative(annual_demand)
    k <- .q_nonnegative(order_cost)
    h <- .q_nonnegative(holding_rate)
    .p_check(d[1L]>0 && model %in% c("all_units","incremental"))
    minimum <- .p_day(moq)
    step <- .p_day(multiple)
    .p_check(step>0)
    first <- max(1,ceiling(minimum/step))*step
    maxq <- .p_day(max_qty)
    thresholds <- vapply(price_tiers,function(r) .p_day(r$min_qty),0L)
    ii <- order(thresholds)
    thresholds <- thresholds[ii]
    .p_check(length(ii)>0L && thresholds[1L]==1L && !anyDuplicated(thresholds))
    price <- lapply(price_tiers[ii],function(r) .q_nonnegative(r$unit_price))
    best <- NULL
    if (maxq < first) return(list(status="INFEASIBLE",code="ERR_NO_FEASIBLE_LOT"))
    tier_optima <- list()
    paid <- .q(0)
    for (tier in seq_along(price)) {
      limit <- if(tier<length(price)) thresholds[tier+1L]-1 else maxq
      lo <- max(first/step,ceiling(thresholds[tier]/step))
      hi <- floor(min(maxq,limit)/step)
      p <- price[[tier]]
      premium <- if(model=="all_units") .q(0) else
        .q_plus(paid,.q_mul(.q(thresholds[tier]-1),p),-1)
      if (lo<=hi) {
        # Within this bracket the full annual cost is constant + b/q + c*q.
        b <- .q_mul(d,.q_plus(k,premium))
        linear <- .q_div(.q_mul(h,p),.q(2))
        if (b[1L]<=0) candidates <- lo else if (linear[1L]==0) candidates <- hi else {
          midpoint <- sqrt(.q_value(b)/.q_value(linear))/step
          # With at most 2^31 grid points, one extra neighbour on either side
          # also covers a floating approximation at an integer boundary.
          candidates <- unique(pmax(lo,pmin(hi,floor(midpoint)+c(-1,0,1,2))))
        }
        tier_best <- NULL
        for (n in step*candidates) {
          q <- .q(n)
          spend <- .q_plus(.q_mul(p,q),premium)
          unit <- .q_div(spend,q)
          buy <- .q_mul(d,unit)
          reorder <- .q_div(.q_mul(d,k),q)
          carry <- .q_div(.q_mul(spend,h),.q(2))
          total <- Reduce(.q_plus,list(buy,reorder,carry))
          if (capital_detail && (is.null(tier_best) || .q_cmp(total,tier_best)<0)) {
            tier_best <- total
            tier_result <- list(min_qty=thresholds[tier],qty=n,total_cost=.q_text(total))
          }
          if (is.null(best) || .q_cmp(total,best)<0) {
            best <- total
            out <- c(list(qty=n),lapply(list(unit_cost=unit,purchase_cost=buy,ordering_cost=reorder,
                                            holding_cost=carry,total_cost=total),.q_text))
            if(capital_detail) {
              out$selected_tier_min_qty <- thresholds[tier]
              out$average_cycle_stock <- .q_text(.q_div(q,.q(2)))
              out$average_inventory_value <- .q_text(.q_div(spend,.q(2)))
            }
          }
        }
      }
      if (capital_detail && lo<=hi) tier_optima[[length(tier_optima)+1L]] <- tier_result
      if (limit>=maxq) break
      if (model=="incremental")
        paid <- .q_plus(paid,.q_mul(.q(thresholds[tier+1L]-thresholds[tier]),p))
    }
    if (capital_detail) out$tier_optima <- tier_optima
    out
  })
}

resilience_time_survival <- function(demand,receipts,opening,threshold="1",sustain_periods=1L,shortage_mode="lost_sales",restoration=NULL) {
  inp <- as.list(environment())
  .p_seed("resilience.time_survival",inp,function() {
    .p_check(identical(shortage_mode,"lost_sales") || identical(shortage_mode,"backorder"))
    backlog <- 0
    gross <- .c_vec(demand)
    arrivals <- .c_vec(receipts,length(gross))
    stock <- .p_dec(opening)
    target <- .q_nonnegative(threshold)
    run <- .p_day(sustain_periods)
    .p_check(target[1L]<=target[2L] && run>0L)
    good <- logical(length(gross))
    trace <- list()
    for (i in seq_along(gross)) {
      stock <- .p_limit(stock+arrivals[i])
      clearance <- min(stock,backlog)
      stock <- stock-clearance
      serve <- min(stock,gross[i])
      stock <- stock-serve
      good[i] <- clearance==backlog && .q_cmp(.q_reduce(serve,1e6),.q_mul(target,.q_reduce(gross[i],1e6)))>=0
      trace[[i]] <- list(day=i-1L,demand=.p_txt(gross[i]),served=.p_txt(serve),shortage=.p_txt(gross[i]-serve),
                         stock=.p_txt(stock),meets_service=good[i])
      if (shortage_mode=="backorder") {
        trace[[i]]$opening_backlog <- .p_txt(backlog)
        trace[[i]]$backlog_served <- .p_txt(clearance)
        backlog <- .p_limit(backlog-clearance+gross[i]-serve)
        trace[[i]]$closing_backlog <- .p_txt(backlog)
      }
    }
    fail <- which(!good)
    recover <- which(diff(as.integer(good))==1L)
    complete <- recover[vapply(recover,function(d) length(good)-d>=run && all(good[(d+1L):length(good)]),TRUE)]
    result <- list(trace=trace,first_failure=if(length(fail)) fail[1L]-1L,sustained_recovery=if(length(complete)) complete[1L],
         temporary_recoveries=as.list(setdiff(recover,complete)),right_censored=!length(complete))
    if (!is.null(restoration)) {
      start <- .p_day(restoration$disruption_day)
      .p_check(start<length(good) && all(good[seq_len(start)]),"ERR_DISRUPTION_BASELINE")
      .p_check("restored_day" %in% names(restoration))
      ttr <- if(!is.null(restoration$restored_day)) .p_day(restoration$restored_day)-start
      .p_check(is.null(ttr) || ttr>=0,"ERR_RESTORATION_DAY")
      tts <- if(length(fail)) fail[1]-1L-start
      lower <- if(is.null(tts)) length(good)-start else tts
      before <- if(!is.null(ttr)) {if(ttr<lower) TRUE else if(!is.null(tts)) FALSE}
      upper_gap <- if(!is.null(ttr)) max(0,ttr-lower)
      exact_gap <- if(!is.null(upper_gap) && (!is.null(tts) || upper_gap==0)) upper_gap
      result$restoration <- list(recovery_gap=exact_gap,recovery_gap_upper_bound=upper_gap,scenario_id=.p_id(restoration$scenario_id),tts=tts,ttr=ttr,tts_lower_bound=lower,
           restoration_before_failure=before,basis="declared_disruption_path")
    }
    result
  })
}

resilience_disruption_impact <- function(world,disruption) {
  inp <- as.list(environment())
  .p_seed("resilience.disruption_impact",inp,function() {
    .p_check(is.list(world))
    if (identical(world$profile, "lane_network")) return(.lr_impact(world, disruption))
    world$disruption <- disruption
    world$qualified_recovery_options <- list()
    r <- plan_customer_solution(world)
    old <- r$baseline
    nextplan <- r$disrupted
    rows <- lapply(.p_named(world$projects),function(p) {
      a <- old$finish_days[[p$id]]
      b <- nextplan$finish_days[[p$id]]
      list(baseline_day=a,disrupted_day=b,delay=if(!is.null(a)&&!is.null(b)) b-a,
           on_time=!is.null(b) && b<=p$due_finish_day)
    })
    if ("impact_detail" %in% names(world))
      .p_check(isTRUE(world$impact_detail) || identical(world$impact_detail,FALSE))
    out <- list(projects=rows,baseline_status=old$status,disrupted_status=nextplan$status,
         penalty_increase=if(!is.null(old$penalty)&&!is.null(nextplan$penalty)) .p_txt(.p_dec(nextplan$penalty)-.p_dec(old$penalty)),
         on_time_kits=r$on_time_kits,on_time_project_margin=r$on_time_project_margin)
    if (isTRUE(world$impact_detail)) {
      out["first_shortage"] <- list(r$first_shortage)
      out$baseline_schedule <- old$schedule
      out$disrupted_schedule <- nextplan$schedule
    }
    out
  })
}

resilience_recovery_plan <- function(world) {
  inp <- as.list(environment())
  .p_seed("resilience.recovery_plan",inp,function() {
    .p_check(is.list(world))
    if (identical(world$profile, "lane_network")) return(.lr_recover(world))
    r <- plan_customer_solution(world)
    options <- lapply(r$alternatives,function(v) {
      v["total_cost"] <- list(if (!is.null(v$penalty)) .p_txt(.p_dec(v$penalty)+.p_dec(v$additional_cost)))
      v
    })
    list(best=r$best_recovery,improvement=r$net_recovery_improvement,options=options,planning_status=r$status)
  })
}

resilience_criticality <- function(supply,orders,failures,criticality_policy=NULL) {
  inp <- as.list(environment())
  .p_seed("resilience.criticality",inp,function() {
    stock <- .p_map(supply,.p_dec)
    baseline <- allocation_optimize(supply,orders)
    .p_check(baseline$status=="OK",baseline$value$code)
    base <- baseline$value
    original <- unlist(base$selected,use.names=FALSE)
    if (!is.null(criticality_policy)) {
      metric <- .p_id(criticality_policy$metric)
      threshold <- .q_nonnegative(criticality_policy$threshold)
      .p_check(metric %in% c("fulfilled_orders","margin","milestones") && .q_cmp(threshold,.q(1))<=0)
      if (metric=="milestones") {
        weights <- .p_map(criticality_policy$milestone_weights,.q_nonnegative)
        .p_check(setequal(names(weights),names(.p_named(orders))))
      }
      measure <- function(selected,margin) {
        if (metric=="milestones") return(Reduce(.q_plus,weights[selected],init=.q(0)))
        .q(if (metric=="fulfilled_orders") length(selected) else margin)
      }
      denominator <- measure(original,base$margin)
    }
    rows <- .p_named(failures)
    cases <- lapply(.p_sort(names(rows)),function(id) {
      lower <- stock
      for (m in names(rows[[id]]$capacity_losses)) {
        .p_check(m %in% names(stock))
        lower[[m]] <- lower[[m]]-.p_dec(rows[[id]]$capacity_losses[[m]])
        .p_check(lower[[m]]>=0)
      }
      fit <- allocation_optimize(lapply(lower,.p_txt),orders)
      if (fit$status!="OK") return(list(id=id,status=if (fit$value$code=="ERR_HARD_COMMITMENTS_INFEASIBLE") "INFEASIBLE" else fit$status,code=fit$value$code))
      after <- fit$value
      chosen <- unlist(after$selected,use.names=FALSE)
      tier <- after$fulfilled_orders_by_tier
      for (k in names(tier)) tier[[k]] <- tier[[k]]-base$fulfilled_orders_by_tier[[k]]
      result <- list(id=id,status="OK",lost_projects=as.list(setdiff(original,chosen)),new_projects=as.list(setdiff(chosen,original)),
           margin_change=.p_txt(.p_dec(after$margin,FALSE)-.p_dec(base$margin,FALSE)),tier_count_change=tier)
      if (!is.null(criticality_policy)) {
        actual <- measure(chosen,after$margin)
        loss <- .q_plus(denominator,actual,-1)
        result$criticality <- list(metric=metric,denominator=.q_text(denominator),loss=.q_text(loss),
            threshold=.q_text(threshold),loss_share=if (denominator[1]>0) .q_text(.q_div(loss,denominator)),
            critical=if (denominator[1]>0) .q_cmp(loss,.q_mul(threshold,denominator))>=0)
      }
      result
    })
    list(baseline=base,failures=cases)
  })
}
