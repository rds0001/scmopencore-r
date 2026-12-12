# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.wf <- function(id, fun) {
  tryCatch({
    value <- fun()
    status <- if (is.null(value$status)) "OK" else value$status
    value$status <- NULL
    c(list(workflow_id=id,status=status), value)
  },
           scm_workflow_result=function(e) c(list(workflow_id=id,status=e$status),e$value),
           scm_input_error=function(e) list(workflow_id=id,status="ERROR",code=e$code))
}
.wf_stop <- function(status, value=list()) {
  stop(structure(list(message=status, call=NULL, status=status, value=value),
                 class=c("scm_workflow_result","error","condition")))
}
.wf_value <- function(result, allowed="OK") {
  if (!result$status %in% allowed) .wf_stop(result$status,list(code=if (is.null(result$value$code)) result$method_id else result$value$code))
  result$value
}
.wf_bom <- function(x) .wf_value(do.call(bom_explode,x))$leaf_requirements
.wf_cash <- function(x,payments) .wf_value(economics_cashflow(x$initial_cash,payments,x$currency))
.wf_ctp <- function(x,ops=x$operations,cap=x$capacities,receipts=x$receipts,material=x$material_demand,gates=x$gates,completion=NULL) {
  promise_ctp(unname(ops),cap,material,x$opening,unname(receipts),gates,completion)
}

assess_order_insertion <- function(inputs) {
  .wf("W02",function() {
    x <- inputs
    if ("manufacturing" %in% names(x)) {
      .p_check(length(x)==1L)
      return(.mf_portfolio(x$manufacturing))
    }
    at <- .p_day(x$as_of)
    current <- .p_named(x$existing_operations)
    added <- .p_named(x$candidate_operations)
    .p_check(length(added)>0L && !length(intersect(names(current),names(added))))
    ops <- c(current,added)
    wip <- .p_named(x$wip)
    .p_check(all(names(wip) %in% names(current)))
    economic <- "comparison" %in% names(x)
    known <- if(is.null(x$known_at)) at else .p_day(x$known_at)
    if(economic && any(vapply(wip,function(w) !is.null(w$known_day) && .p_day(w$known_day)>known,FALSE)))
      return(list(status="UNDETERMINED",code="ERR_WIP_SNAPSHOT"))
    consumed <- .wf_value(schedule_execution_bindings(x$wip,at,known_at=if(economic) known else NULL))
    if(economic && length(consumed$cancellations)) return(list(status="UNDETERMINED",code="ERR_CANCELLED_CONTRACT_STATE"))
    held <- if(economic) .p_named(consumed$bindings) else list()
    completed <- character()
    for (id in names(ops)) {
      op <- ops[[id]]
      op$ready_day <- max(at,.p_day(op$ready_day))
      job <- wip[[id]]
      if (!is.null(job)) {
        left <- consumed$remaining_work[[id]]
        if (left==0L) { completed <- c(completed,id); next }
        if (!is.null(job$actual_start)) {
          modes <- Filter(function(m) job$resource %in% names(m$loads) && .p_dec(m$loads[[job$resource]]) > 0,op$modes)
          .p_check(length(modes)>0L)
          if (!job$preemptible) {
            op$fixed_start <- at
          }
          op$modes <- lapply(modes,function(m) { m$duration <- left; m })
        }
      }
      lock <- held[[id]]
      if(!is.null(lock)) {
        op$fixed_start <- lock$start
        modes <- Filter(function(m) lock$resource %in% names(m$loads) && .p_dec(m$loads[[lock$resource]])>0,op$modes)
        .p_check(length(modes)>0,"ERR_WIP_MODE")
        op$modes <- lapply(modes,function(m) {m$duration <- lock$finish-lock$start; m})
      }
      ops[[id]] <- op
    }
    ops[completed] <- NULL
    for (id in names(ops)) ops[[id]]$predecessors <- setdiff(unlist(ops[[id]]$predecessors,use.names=FALSE),completed)
    launch <- .p_id(x$consume_at)
    .p_check(launch %in% names(added))
    need <- x$material_demand
    need[completed] <- NULL
    bill <- x$candidate_bom
    if(economic || !is.null(x$known_at)) {
      if(is.null(bill$as_of)) bill$as_of <- at
      bill$known_at <- if(is.null(bill$known_at)) known else min(known,.p_day(bill$known_at))
    }
    bom <- .wf_bom(bill)
    use <- .p_map(need[[launch]],.p_dec)
    for (m in names(bom)) use[[m]] <- .p_limit(.c_get(use,m)+.p_dec(bom[[m]]))
    need[[launch]] <- lapply(use,.p_txt)
    gates <- x$gates
    gates[completed] <- NULL
    if("comparison" %in% names(x)) return(.order_comparison(x,ops,need,bom,completed,consumed,bill))
    plan <- .wf_value(.wf_ctp(x,ops=ops,material=need,gates=gates,completion=names(added)))
    finish <- max(vapply(plan$schedule[names(added)],"[[",0,"finish"))
    late <- max(0,finish-.p_day(x$due_day))
    margin <- .p_limit(.p_dec(x$price)-.p_dec(x$incremental_cost)-.p_dec(x$late_penalty_per_day)*late)
    list(finish_day=finish,on_time=!late,margin=.p_txt(margin),component_requirements=bom,schedule=plan$schedule)
  })
}

assess_engineering_change <- function(inputs) {
  .wf("W04",function() {
    x <- inputs
    old <- .wf_bom(x$old_bom)
    new <- .wf_bom(x$new_bom)
    if (!is.null(x$execution)) return(.ec_workflow(x,old,new))
    impact <- .wf_value(bom_change_impact(old,new,x$available,x$reuse_rules))
    costs <- .p_map(x$unit_costs,.p_dec)
    .p_check(all(names(impact$to_procure) %in% names(costs)))
    material <- .p_limit(sum(vapply(names(impact$to_procure),function(m)
      .p_ratio(.p_dec(impact$to_procure[[m]]),costs[[m]],1e6),0)))
    total <- .p_limit(material+.p_dec(x$additional_work_cost))
    contribution <- .wf_value(economics_contribution(list(),list(
      list(id="change",kind="revenue",amount=x$change_price),
      list(id="cost",kind="variable_cost",amount=.p_txt(total))),x$currency))
    milestones <- .wf_value(project_change_milestones(x$jobs,x$changed_durations,x$milestones))$milestones
    cash <- lapply(milestones,function(m) list(id=paste0("receipt:",m$id),day=m$payment_day,amount=m$amount))
    cash[[length(cash)+1L]] <- list(id="change:cost",day=.p_day(x$cost_day),amount=.p_txt(-total))
    c(impact,list(material_cost=.p_txt(material),change_cost=.p_txt(total),contribution_delta=contribution$delta,
                  milestones=milestones,peak_funding=.wf_cash(x,cash)$peak_funding))
  })
}

plan_commissioning <- function(inputs) {
  .wf("W06",function() {
    x <- inputs
    if ("commissioning_portfolio" %in% names(x))
      return(.commissioning_portfolio(x$commissioning_portfolio))
    plan <- .wf_value(.wf_ctp(x,ops=x$activities))
    rows <- .p_named(x$sections)
    sections <- lapply(rows,function(r) {
      id <- .p_id(r$completion_operation)
      .p_check(id %in% names(plan$schedule))
      finish <- plan$schedule[[id]]$finish
      list(finish_day=finish,on_time=finish<=.p_day(r$due_day),payment_day=finish+.p_day(r$payment_lag))
    })
    payments <- lapply(rows,function(r) list(id=paste0("section:",r$id),day=sections[[r$id]]$payment_day,
                                               amount=.p_txt(.p_dec(r$payment))))
    paid <- lapply(.p_named(x$expenses),function(r) list(id=paste0("expense:",r$id),day=.p_day(r$day),
                                                         amount=.p_txt(-.p_dec(r$amount))))
    cash <- .wf_cash(x,unname(c(payments,paid)))
    list(schedule=plan$schedule,sections=sections,finish_day=plan$finish_day,peak_funding=cash$peak_funding,cash_trace=cash$trace)
  })
}

coordinate_recovery <- function(inputs) {
  .wf("W08",function() {
    x <- inputs
    receipts <- .p_named(x$receipts)
    recovery_ctp <- function(cap, stock) {
      promise_ctp(unname(x$operations),cap,x$material_demand,x$opening,unname(stock),x$gates,
                  known_at=x$known_at,planning_day=x$planning_day)
    }
    baseline <- recovery_ctp(x$capacities,receipts)$value
    key <- .p_id(x$disruption$receipt_id)
    .p_check(key %in% names(receipts))
    receipts[[key]]$day <- .p_day(x$disruption$revised_day)
    rows <- .p_named(x$options)
    ids <- .p_sort(names(rows))
    .p_check(length(ids)<=12L,"ERR_ENUMERATION_LIMIT")
    due <- .p_day(x$due_day)
    rate <- .p_dec(x$daily_penalty)
    best <- Inf
    chosen <- NULL
    results <- list()
    limit <- if (!is.null(x$max_action_kg_co2e)) .p_dec(x$max_action_kg_co2e)
    report_carbon <- !is.null(limit) || any(vapply(rows,function(o) "kg_co2e" %in% names(o),FALSE))
    eval <- function(selected) {
      active <- rows[selected]
      reasons <- character()
      for (action in active) {
        if (!isTRUE(action$qualified)) reasons <- c(reasons,
            if (is.null(action$qualified)) "qualification_missing" else "qualification_denied")
      }
      groups <- unlist(lapply(active,"[[","exclusive_group"),use.names=FALSE)
      replaces <- unlist(lapply(active,function(o) o$expedite$receipt_id),use.names=FALSE)
      if (anyDuplicated(groups)) reasons <- c(reasons,"exclusive_group")
      if (anyDuplicated(replaces)) reasons <- c(reasons,"duplicate_expedite")
      stock <- receipts
      cap <- x$capacities
      extra <- 0
      flows <- list()
      for (action in active) {
        cost <- .p_dec(action$cost)
        if (!is.null(action$approval_limit) && cost>.p_dec(action$approval_limit)) {
          approved <- action$approval_granted
          .p_check(is.null(approved) || .ec_bool(approved))
          if (!isTRUE(approved)) reasons <- c(reasons,if (is.null(approved)) "approval_missing" else "approval_denied")
        }
        extra <- .p_limit(extra+cost)
        flows[[length(flows)+1L]] <- list(id=paste0("action:",action$id),day=.p_day(action$cash_day),amount=.p_txt(-cost))
        res <- action$expedite
        if (!is.null(res)) {
          .p_check(res$receipt_id %in% names(stock))
          date <- .p_day(res$day)
          if (date>=receipts[[res$receipt_id]]$day) reasons <- c(reasons,"no_acceleration")
          stock[[res$receipt_id]]$day <- date
        }
        add <- .p_named(if(is.null(action$extra_receipts)) list() else action$extra_receipts)
        if (length(intersect(names(add),names(stock)))) reasons <- c(reasons,"duplicate_receipt")
        stock <- c(stock,add)
        for (c in action$capacity_increments) {
          index <- .p_day(c$day)+1L
          .p_check(c$resource %in% names(cap) && index<=length(cap[[c$resource]]))
          cap[[c$resource]][[index]] <- .p_txt(.p_limit(.p_dec(cap[[c$resource]][[index]])+.p_dec(c$qty)))
        }
      }
      result <- list(actions=as.list(selected),status="INELIGIBLE",finish_day=NULL,penalty=NULL,
                     action_cost=.p_txt(extra),total_cost=NULL,peak_funding=NULL)
      if (length(reasons)) {
        result$rejection_reasons <- as.list(.p_sort(unique(reasons)))
        if (all(reasons %in% c("qualification_missing","approval_missing"))) result$status <- "UNDETERMINED"
        return(result)
      }
      candidate <- recovery_ctp(cap,stock)
      result$status <- candidate$status
      if (candidate$status!="OK") return(result)
      finish <- candidate$value$finish_day
      penalty <- .p_limit(max(0,finish-due)*rate)
      total <- .p_limit(penalty+extra)
      flows[[length(flows)+1L]] <- list(id="penalty",day=finish,amount=.p_txt(-penalty))
      result$finish_day <- finish
      result$penalty <- .p_txt(penalty)
      result$total_cost <- .p_txt(total)
      result$peak_funding <- .wf_cash(x,flows)$peak_funding
      result
    }
    for (count in 0:length(ids)) {
      sets <- if (count==0) list(character()) else utils::combn(ids,count,simplify=FALSE)
      for (set in sets) {
        result <- eval(set)
        if (report_carbon) {
          known <- all(vapply(rows[set],function(o) !is.null(o$kg_co2e),FALSE))
          carbon <- if (known) .p_limit(sum(vapply(rows[set],function(o) .p_dec(o$kg_co2e),0)))
          result["action_kg_co2e"] <- list(if (known) .p_txt(carbon))
          if (!is.null(limit) && result$status=="OK" && (!known || carbon>limit)) {
            result$status <- if (known) "INELIGIBLE" else "UNDETERMINED"
            result$rejection_reasons <- list(if (known) "emissions_limit" else "emissions_missing")
          }
        }
        results[[length(results)+1L]] <- result
        if (result$status=="OK" && .p_dec(result$total_cost)<best) {
          best <- .p_dec(result$total_cost)
          chosen <- set
        }
      }
    }
    base <- results[[1L]]
    list(status=if(is.finite(best)) "OK" else base$status,baseline_finish=baseline$finish_day,disrupted_finish=base$finish_day,best_actions=if(is.null(chosen)) NULL else as.list(chosen),
         options=results,net_improvement=if(!is.null(base$total_cost) && is.finite(best)) .p_txt(.p_dec(base$total_cost)-best))
  })
}

select_substitute_kit <- function(inputs) {
  .wf("W03",function() {
    x <- inputs
    candidates <- .p_named(x$candidates)
    checks <- .wf_value(bom_select_configuration(x$candidates,x$facts,x$as_of))
    engineering <- list()
    if(!is.null(x$engineering)) {
        declared <- lapply(x$candidates,function(r) {r$installed_bill <- r$components; r})
        checked <- bom_select_configuration(declared,x$facts,x$as_of,engineering=x$engineering)
        if(is.null(checked$value$configurations)) .wf_value(checked)
        engineering <- checked$value$configurations
    }
    eligible <- unlist(checks$eligible,use.names=FALSE)
    unknown <- unlist(checks$undetermined,use.names=FALSE)
    options <- list()
    best <- NULL
    score <- NULL
    for (id in .p_sort(names(candidates))) {
      option <- candidates[[id]]
      status <- if (id %in% eligible) "OK" else if (id %in% unknown) "UNDETERMINED" else "BLOCK"
      finish <- NULL
      cost <- .p_dec(option$additional_cost)
      if(id %in% names(engineering)) {
          assessed <- engineering[[id]]
          if(assessed$status=="BLOCK") status <- "BLOCK"
          else if(assessed$status=="REVIEW" && status=="OK") status <- "UNDETERMINED"
          if(status=="OK" && any(vapply(names(assessed$components),function(k)
              .q_cmp(.q_nonnegative(.c_get(option$components,k)),.q_nonnegative(assessed$components[[k]]))<0,FALSE)))
              status <- "BLOCK"
      }
      if (status=="OK") {
        need <- stats::setNames(list(option$components),.p_id(option$consume_at))
        plan <- promise_ctp(option$operations,option$capacities,need,option$opening,option$receipts,option$gates)
        status <- plan$status
        finish <- plan$value$finish_day
        if (status=="OK" && .p_score_wins(-c(finish,cost),score)) {
          best <- id
          score <- -c(finish,cost)
        }
      }
      options[[id]] <- list(status=status,finish_day=finish,cost=.p_txt(cost))
      if(id %in% names(engineering)) {
          base <- list()
          for(slot in x$engineering$base_configuration)
              base[[slot$part]] <- .q_plus(.mb_value(base[[slot$part]],.q(0)),.q_nonnegative(slot$qty))
          delta <- .mb_empty()
          for(k in union(names(base),names(option$components))) {
              change <- .q_plus(.q_nonnegative(.c_get(option$components,k)),.mb_value(base[[k]],.q(0)),-1)
              if(change[1]!=0) delta[[k]] <- .q_text(change)
          }
          options[[id]]$component_delta <- delta
          options[[id]]["engineering_cost"] <- list(engineering[[id]]$cost)
          options[[id]]$footprint <- list(status="UNDETERMINED",code="FOOTPRINT_MISSING")
      }
      if(!is.null(option$footprint)) {
          carbon <- do.call(emissions_product_footprint,option$footprint)
          options[[id]]$footprint <- c(carbon$value,list(status=carbon$status))
      }
    }
    list(status=if (!is.null(best)) "OK" else if(any(vapply(options,function(o) o$status=="UNDETERMINED",TRUE))) "UNDETERMINED" else "INFEASIBLE",best=best,options=options)
  })
}

allocate_scarce_components <- function(inputs) {
  .wf("W05",function() {
    x <- inputs
    if ("scarce_portfolio" %in% names(x)) {
      .p_check(identical(names(x),"scarce_portfolio"),"ERR_PORTFOLIO_PROFILE")
      return(.scarce_portfolio(x$scarce_portfolio))
    }
    rows <- .p_named(x$orders)
    candidates <- excluded <- list()
    for (id in .p_sort(names(rows))) {
      r <- rows[[id]]
      if (!isTRUE(r$qualified)) {
        if (isTRUE(r$mandatory)) .wf_stop(if(identical(r$qualified,FALSE)) "BLOCK" else "UNDETERMINED",list(code="ERR_MANDATORY_QUALIFICATION"))
        excluded[[length(excluded)+1L]] <- id
        next
      }
      structure <- r$bom
      structure$qty <- r$kits
      need <- .wf_bom(structure)
      candidates[[length(candidates)+1L]] <- list(id=id,tier=r$tier,requirements=need,margin=r$margin,mandatory=r$mandatory)
    }
    choice <- .wf_value(allocation_capacity_value(x$supply,candidates,x$changes))
    a <- choice$baseline
    unmet <- .p_sort(setdiff(vapply(candidates,"[[","","id"),unlist(a$selected,use.names=FALSE)))
    list(selected=a$selected,used=a$used,margin=a$margin,unmet_orders=as.list(unmet),
         excluded=excluded,capacity_values=choice$changes)
  })
}

plan_partner_rebalance <- function(inputs) {
  .wf("W07",function() {
    x <- inputs
    if ("guaranteed_service" %in% names(x)) {
      profile <- x$guaranteed_service
      x$guaranteed_service <- NULL
      plan <- plan_partner_rebalance(x)
      plan$workflow_id <- NULL
      proof <- do.call(multiechelon_guaranteed_service,profile)
      plan$guaranteed_service <- list(status=proof$status,value=proof$value)
      if (plan$status=="OK") plan$status <- proof$status
      return(plan)
    }
    if("distribution_replay" %in% names(x)) {
      .p_check(length(x)==1L)
      return(.dr_compare(x$distribution_replay))
    }
    if("policy_comparison" %in% names(x)) {
      .p_check(length(x)==1L)
      return(.partner_compare(x$policy_comparison))
    }
    total <- .wf_value(multiechelon_echelon_stock(x$root,x$edges,x$inventory,x$transit,x$external_backorders))
    ids <- unlist(total$nodes,use.names=FALSE)
    stock <- stats::setNames(as.list(numeric(length(ids))),ids)
    for (row in x$inventory) if (isTRUE(row$disposal_right) && row$node %in% ids) {
      amount <- .p_dec(row$qty)
      .p_check(amount %% 1e6==0)
      stock[[row$node]] <- .p_limit(stock[[row$node]]+amount/1e6)
    }
    allocation <- .wf_value(multiechelon_rebalance(stock,x$demand,x$protected,x$lanes,x$shortage_cost))
    c(list(echelon_stock=total$echelon_stock), allocation,
      list(savings=.p_txt(.p_dec(allocation$without_transfer_cost)-.p_dec(allocation$total_cost))))
  })
}

price_spares_service <- function(inputs) {
  .wf("W09",function() {
    x <- inputs
    scenarios <- .p_named(x$scenarios)
    pools <- .p_named(x$pools)
    weight <- vapply(scenarios,function(p) .p_dec(p$weight),0)
    .p_check(sum(weight)==1e6)
    target <- .p_dec(x$target_fill)
    .p_check(target<=1e6)
    charge <- .p_dec(x$unserved_unit_day_cost)
    opts <- list()
    best <- NULL
    bestcost <- Inf
    target_sla <- if("target_sla" %in% names(x)) .p_dec(x$target_sla) else NULL
    if(!is.null(target_sla)) .p_check(target_sla<=1e6 && length(unique(vapply(pools,function(p) .p_day(p$cycle$sla_days),0L)))==1L)
    uncertain <- FALSE
    assets <- if (is.null(x$installed_base)) list() else .p_named(x$installed_base)
    revisions <- unique(vapply(assets,function(asset) .p_id(asset$revision),""))
    ceiling_cost <- if (!is.null(x$max_cost)) .p_dec(x$max_cost)
    for (id in .p_sort(names(pools))) {
      pool <- pools[[id]]
      cost <- .p_dec(pool$annual_cost)
      outcomes <- list()
      immediate <- total <- satisfied <- pending <- 0
      for (s in scenarios) {
        fit <- .wf_value(service_spares(s$failures,pool$initial_spares,pool$repair_capacity,pool$repair_days,pool$cycle))
        if(!is.null(target_sla)) {
          satisfied <- satisfied+weight[[s$id]]*fit$restored_on_time
          pending <- pending+weight[[s$id]]*fit$pending_within_sla
        }
        daily <- lapply(fit$trace,function(entry) entry$backlog)
        outcomes[[s$id]] <- list(backlog=daily,downtime_unit_days=sum(unlist(daily)),
                                 ending_serviceable=fit$ending_serviceable,ending_backlog=fit$ending_backlog)
        backlog <- served <- requested <- 0
        for (r in fit$trace) {
          served <- served+if(is.null(r$immediate)) max(0,r$served-backlog) else r$immediate
          requested <- requested+r$failures
          backlog <- r$backlog
          cost <- .p_limit(cost+.p_ratio(weight[[s$id]],backlog*charge,1e6))
        }
        total <- .p_limit(total+weight[[s$id]]*requested)
        immediate <- .p_limit(immediate+weight[[s$id]]*served)
      }
      fill <- if (total>0) immediate/total else NULL
      eligible <- !is.null(fill) && fill>=target/1e6
      bounds <- list()
      if(!is.null(target_sla)) {
        lo <- if(total>0) satisfied/total
        hi <- if(total>0) (satisfied+pending)/total
        bounds <- list(sla_rate_lower=if(!is.null(lo)) .scm_text(lo),sla_rate_upper=if(!is.null(hi)) .scm_text(hi))
        if(eligible && lo<target_sla/1e6) {
          if(hi>=target_sla/1e6) eligible <- NULL else eligible <- FALSE
        }
      }
      if (length(revisions)) {
        approvals <- list()
        for (entry in pool$exchange_approvals) {
          key <- .p_id(entry$revision)
          flag <- entry$qualified
          .p_check(!key %in% names(approvals) && (is.null(flag) || .ec_bool(flag)))
          approvals[key] <- list(flag)
        }
        coverage <- stats::setNames(lapply(revisions,function(key) approvals[[key]]),revisions)
        bounds$revision_coverage <- coverage
        if (any(vapply(coverage,isFALSE,FALSE))) eligible <- FALSE
        else if (isTRUE(eligible) && any(vapply(coverage,is.null,FALSE))) eligible <- NULL
      }
      if (!is.null(ceiling_cost) && cost>ceiling_cost) eligible <- FALSE
      if (is.null(eligible)) uncertain <- TRUE
      opts[[id]] <- c(bounds,list(scenarios=outcomes,fill_rate=if(!is.null(fill)) .scm_text(fill),cost=.p_txt(cost),eligible=eligible))
      if (isTRUE(eligible) && cost<bestcost) { best <- id; bestcost <- cost }
    }
    list(status=if(uncertain || (is.null(best) && any(vapply(opts,function(p) is.null(p$fill_rate),FALSE)))) "UNDETERMINED" else if(is.null(best)) "INFEASIBLE" else "OK", best=best,options=opts)
  })
}

plan_field_service <- function(inputs) {
  .wf("W10",function() {
    x <- inputs
    blocked <- missing <- character()
    jobs <- .p_named(x$jobs)
    unserved <- as.list(.p_sort(names(jobs)))
    for (job in jobs) {
      for (key in job$required_evidence) {
        flag <- x$evidence[[.p_id(key)]]
        .p_check(is.null(flag) || (is.logical(flag) && length(flag)==1L && !is.na(flag)))
        if (is.null(flag)) missing <- union(missing,key) else if (!flag) blocked <- union(blocked,key)
      }
    }
    if (length(blocked) || length(missing)) .wf_stop(if(length(blocked)) "BLOCK" else "UNDETERMINED",
            list(blocked=as.list(.p_sort(blocked)),missing=as.list(.p_sort(missing)),unserved_jobs=unserved))
    result <- service_dispatch(x$jobs,x$teams,x$travel_time,x$distance)
    if (result$status=="INFEASIBLE")
      .wf_stop("INFEASIBLE",list(code=result$value$code,unserved_jobs=unserved))
    fit <- .wf_value(result)
    travel <- .p_ratio(.p_dec(fit$distance),.p_dec(x$unit_travel_cost),1e6)
    costs <- list(travel_cost=.p_txt(travel))
    if ("unit_wait_cost" %in% names(x)) {
      teams <- .p_named(x$teams)
      waiting <- 0
      for (team in names(fit$routes)) {
        location <- teams[[team]]$depot
        clock <- teams[[team]]$shift_start
        for (job in fit$routes[[team]]) {
          visit <- jobs[[job]]
          arrival <- clock + .p_day(x$travel_time[[location]][[visit$location]])
          clock <- fit$finish_days[[job]]
          waiting <- waiting + (clock - visit$duration - arrival)
          location <- visit$location
        }
      }
      idle <- .p_limit(waiting * .p_dec(x$unit_wait_cost))
      costs <- c(costs,list(waiting_time=waiting,waiting_cost=.p_txt(idle),
                            travel_and_wait_cost=.p_txt(travel+idle)))
    }
    c(fit,costs)
  })
}

plan_obsolescence <- function(inputs) {
  .wf("W11",function() {
    x <- inputs
    if ("portfolio" %in% names(x)) {
      .p_check(length(x)==1L,"ERR_PORTFOLIO_PROFILE")
      return(.obsolescence_portfolio(x$portfolio))
    }
    if ("fleet" %in% names(x)) {
        .scm_require(identical(names(x),"fleet"),"ERR_FLEET_PROFILE")
        return(.retrofit_fleet(x$fleet))
    }
    programs <- .p_named(x$programs)
    .p_check(!"NONE" %in% names(programs))
    best <- NULL
    bestcost <- Inf
    results <- list()
    for (id in c("NONE",.p_sort(names(programs)))) {
      prog <- programs[[id]]
      scenarios <- .p_named(x$scenarios)
      if (!is.null(prog) && !isTRUE(prog$qualified)) {
        results[[id]] <- list(status="INELIGIBLE",qty=NULL,expected_cost=NULL)
        next
      }
      cost <- 0
      if (!is.null(prog)) {
        date <- .p_day(prog$day)
        cap <- .p_day(prog$retrofit_capacity)
        cost <- .p_dec(prog$program_cost)
        .p_check(setequal(names(prog$retired_demand),names(scenarios)))
        usable <- TRUE
        for (s in names(scenarios)) {
          qty <- .c_vec(scenarios[[s]]$demand,parse=.p_day)
          retired <- .c_vec(prog$retired_demand[[s]],length(qty),parse=.p_day)
          if(any(retired>qty | retired>cap | (retired>0 & seq_along(qty)-1L<date))) usable <- FALSE
          qty <- qty-retired
          scenarios[[s]]$demand <- as.list(qty)
        }
        if (!usable) {
          results[[id]] <- list(status="INELIGIBLE",qty=NULL,expected_cost=NULL)
          next
        }
      }
      fit <- .wf_value(service_last_time_buy(unname(scenarios),x$opening_stock,x$quantities,x$unit_cost,x$shortage_cost,
                                             x$holding_cost,x$salvage_value,x$expiry_day,x$shelf))
      total <- .p_limit(.p_dec(fit$expected_cost,FALSE)+cost)
      results[[id]] <- list(status="OK",qty=fit$qty,expected_cost=.p_txt(total))
      if (total<bestcost) { best <- id; bestcost <- total }
    }
    list(best=best,plans=results)
  })
}
