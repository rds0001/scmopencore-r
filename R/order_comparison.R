# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.oc_empty <- function() structure(list(),names=character())

.order_comparison <- function(x,ops,needs,bom,done,binding,bill) {
  cterms <- x$comparison
  at <- .p_day(x$as_of)
  known <- if(is.null(x$known_at)) at else .p_day(x$known_at)
  candidate <- .p_id(cterms$candidate_id)
  old <- names(.p_named(x$existing_operations))
  added <- names(.p_named(x$candidate_operations))
  for(op in x$existing_operations)
    .p_check(all(unlist(op$predecessors,use.names=FALSE) %in% old),"ERR_EXISTING_DEPENDENCY")
  .p_check(all(names(x$material_demand) %in% c(old,added)) && all(names(x$gates) %in% c(old,added)),"ERR_OPERATION_ID")
  orders <- .p_named(cterms$existing_orders)
  .p_check(!candidate %in% names(orders),"ERR_ORDER_ID")
  orders[[candidate]] <- list(operations=.p_sort(added),
    release_day=if(is.null(cterms$candidate_release_day)) at else cterms$candidate_release_day,
    due_day=x$due_day,late_penalty_per_day=x$late_penalty_per_day,penalty_cap=cterms$candidate_penalty_cap)
  owner <- .oc_empty()
  for(id in names(orders)) {
    v <- orders[[id]]
    members <- unlist(v$operations,use.names=FALSE)
    .p_check(length(members)>0 && all(members %in% c(old,added)) && !anyDuplicated(members) &&
             !length(intersect(names(owner),members)),"ERR_ORDER_COVERAGE")
    v$operations <- members
    v$due_day <- .p_day(v$due_day)
    v$release_day <- .p_day(v$release_day)
    v$rate <- .p_dec(v$late_penalty_per_day)
    if(!is.null(v$penalty_cap)) v$cap <- .p_dec(v$penalty_cap)
    for(k in members) owner[[k]] <- id
    orders[[id]] <- v
  }
  .p_check(setequal(names(owner),c(old,added)),"ERR_ORDER_COVERAGE")
  capacities <- .p_map(x$capacities,function(v) vapply(v,.p_dec,0.0))
  sizes <- unique(lengths(capacities))
  .p_check(length(sizes)==1L && sizes>0 && at<=sizes)
  horizon <- sizes[[1]]
  span <- if(is.null(cterms$aggregate_period_days)) horizon else .p_day(cterms$aggregate_period_days)
  .p_check(span>0,"ERR_AGGREGATE_PERIOD")
  needs <- .p_map(needs,function(v) .p_map(v,.p_dec))
  materials <- unique(c(names(x$opening),unlist(lapply(needs,names),use.names=FALSE)))
  launch <- x$consume_at
  dated_kits <- withdrawals <- list()
  if(at<horizon && any(vapply(bill$edges,function(e) any(c("valid_from","valid_to") %in% names(e)),FALSE))) {
    boundaries <- unique(c(at,unlist(lapply(bill$edges,function(e) c(e$valid_from,e$valid_to)))))
    for(t in seq.int(at,horizon-1L)) {
      if(t %in% boundaries) {
        bill$as_of <- t
        kit <- .wf_bom(bill)
        use <- .p_map(x$material_demand[[launch]],.p_dec)
        for(m in names(kit)) use[[m]] <- .p_limit(.c_get(use,m)+.p_dec(kit[[m]]))
        materials <- union(materials,names(use))
      }
      dated_kits[[as.character(t)]] <- kit
      withdrawals[[as.character(t)]] <- use
    }
  }
  supply <- .oc_empty()
  for(m in materials)
    supply[[m]] <- rep(if(is.null(x$opening[[m]])) 0 else .p_dec(x$opening[[m]]),horizon)
  for(r in .p_named(x$receipts)) {
    t <- .p_day(r$day)
    if(t<at || t>=horizon || (!is.null(r$known_day) && .p_day(r$known_day)>known)) next
    m <- .p_id(r$material)
    if(is.null(supply[[m]])) supply[[m]] <- numeric(horizon)
    ix <- seq.int(t+1,horizon)
    supply[[m]][ix] <- .p_limit(supply[[m]][ix]+.p_dec(r$qty))
  }
  wip <- .p_named(x$wip)
  held <- names(.p_named(binding$bindings))
  for(k in names(wip)) if(!is.null(wip[[k]]$actual_start))
    .p_check(.p_day(wip[[k]]$actual_start)>=orders[[owner[[k]]]]$release_day,"ERR_WIP_RELEASE")
  completed <- .oc_empty()
  for(k in done) {
    w <- wip[[k]]
    if(is.null(w[["actual_finish"]])||(!is.null(w$actual_finish_known_day)&&.p_day(w$actual_finish_known_day)>known)) return(list(status="UNDETERMINED",code="ERR_COMPLETION_DATE"))
    t <- .p_day(w[["actual_finish"]])
    .p_check(t<=at && (is.null(w$actual_start)||t>=.p_day(w$actual_start)),"ERR_COMPLETION_DATE")
    completed[[k]] <- t
  }
  unclear <- character()
  for(k in names(ops)) {
    op <- ops[[k]]
    op$ready_day <- max(.p_day(op$ready_day),orders[[owner[[k]]]]$release_day)
    w <- wip[[k]]
    if(!is.null(w$actual_start)||k %in% held) {
      mode <- if(is.null(w$actual_mode)) op$fixed_mode else w$actual_mode
      if(is.null(mode) && length(op$modes)>1) unclear <- c(unclear,k)
      if(!is.null(mode)) {
        .p_check(mode %in% names(.p_named(op$modes)),"ERR_WIP_MODE")
        op$fixed_mode <- mode
      }
    }
    ops[[k]] <- op
  }
  limit <- if(is.null(cterms$node_limit)) 20000L else .p_day(cterms$node_limit)
  price <- .p_dec(x$price); direct <- .p_dec(x$incremental_cost)
  currency <- .p_id(cterms$currency)
  rules <- c("fine","FIFO","EDD","SPT","material_mrp","aggregate_capacity")
  solve <- function(included,active) {
    jobs <- ops[intersect(names(ops),included)]
    gates <- stats::setNames(lapply(names(jobs),function(k) x$gates[[k]]),names(jobs))
    cleared <- .pr_cleared(unname(jobs),gates,known)
    if(!is.null(cleared$status) || length(intersect(unclear,included))) {
      fail <- if(!is.null(cleared$status)) cleared else list(status="UNDETERMINED",code="ERR_WIP_MODE_UNKNOWN")
      return(stats::setNames(rep(list(fail),length(rules)),rules))
    }
    .oc_plans(cleared$jobs,orders[active],owner,completed[intersect(names(completed),included)],needs,
              capacities,supply,at,horizon,candidate,direct,limit,known,launch,withdrawals,span)
  }
  before <- solve(old,.p_sort(setdiff(names(orders),candidate)))
  after <- solve(c(old,added),.p_sort(names(orders)))
  comparisons <- .oc_empty()
  for(rule in rules) {
    a <- before[[rule]]
    b <- after[[rule]]
    row <- list(without_order=a,with_order=b)
    if(!is.null(a$relevant_cost) && !is.null(b$relevant_cost)) {
      delta <- .p_limit(.p_dec(b$relevant_cost)-.p_dec(a$relevant_cost))
      changes <- .oc_empty()
      for(id in names(a$orders)) {
        first <- a$orders[[id]]; second <- b$orders[[id]]
        changes[[id]] <- list(before=first$finish_day,after=second$finish_day,
          shift_days=second$finish_day-first$finish_day,
          penalty_delta=.p_txt(.p_dec(second$penalty)-.p_dec(first$penalty)))
      }
      row$existing_order_changes <- changes
      moved <- .oc_empty()
      for(k in names(a$schedule)) if(!identical(a$schedule[[k]],b$schedule[[k]]))
        moved[[k]] <- list(before=a$schedule[[k]],after=b$schedule[[k]])
      row$operation_changes <- moved
      row$affected_existing_orders <- as.list(.p_sort(unique(unlist(owner[names(moved)],use.names=FALSE))))
      row$incremental_portfolio_cost <- .p_txt(delta)
      row$contribution_delta <- .p_txt(price-delta)
    }
    comparisons[[rule]] <- row
  }
  a <- before$fine; b <- after$fine
  if(length(dated_kits) && launch %in% names(b$schedule))
    bom <- dated_kits[[as.character(b$schedule[[launch]]$start)]]
  result <- list(currency=currency,comparisons=comparisons,component_requirements=bom,decision="UNDETERMINED",
                 as_of=at,known_at=known,execution=list(remaining_work=binding$remaining_work,consumed_material=binding$consumed_material,
                   bindings=binding$bindings,historical_finishes=completed))
  if(b$status!="OK" || a$status!="OK") {
    result$status <- if(b$status!="OK") b$status else a$status
    if(b$status=="INFEASIBLE" && a$status=="OK") result$decision <- "DECLINE"
    return(result)
  }
  margin <- comparisons$fine$contribution_delta
  result$decision <- if(.p_dec(margin,FALSE)>0) "ACCEPT" else if(.p_dec(margin,FALSE)<0) "DECLINE" else "INDIFFERENT"
  c(result,list(finish_day=b$orders[[candidate]]$finish_day,on_time=b$orders[[candidate]]$late_days==0,
                margin=margin,schedule=b$schedule))
}

.oc_plans <- function(tasks,orders,owner,completed,needs,cap,supply,at,horizon,candidate,incremental,limit,known,launch,withdrawals,period_days) {
  options <- unresolved <- .oc_empty()
  ids <- .p_sort(names(tasks))
  sequence <- character()
  while(length(sequence)<length(ids)) {
    ready <- Filter(function(k) all(unlist(tasks[[k]]$predecessors,use.names=FALSE) %in% sequence),setdiff(ids,sequence))
    .p_check(length(ready)>0,"ERR_OPERATION_CYCLE")
    sequence <- c(sequence,ready[[1]])
  }
  for(k in sequence) {
    op <- tasks[[k]]
    fixed <- if(is.null(op$fixed_start)) NULL else .p_day(op$fixed_start)
    latest <- if(is.null(op$latest_finish)) horizon else min(horizon,.p_day(op$latest_finish))
    modes <- .p_named(op$modes)
    .p_check(length(modes)>0 && (is.null(op$fixed_mode)||op$fixed_mode %in% names(modes)))
    opts <- list()
    mode_ids <- .p_sort(names(modes))
    for(id in mode_ids) {
      mode <- modes[[id]]
      span <- .p_day(mode$duration)
      .p_check(span>0)
      loads <- .p_map(mode$loads,.p_dec)
      .p_check(length(loads)>0 && all(names(loads) %in% names(cap)) && any(unlist(loads)>0),"ERR_MODE_LOADS")
      cost <- if(is.null(mode$execution_cost)) 0 else .p_dec(mode$execution_cost)
      if((!is.null(op$fixed_mode) && op$fixed_mode!=id) || op$ready_day>latest-span) next
      mode_ready <- op$ready_day
      mode_end <- latest
      gate <- if("qualified" %in% names(mode)) mode$qualified else TRUE
      if(is.list(gate) && !is.null(gate)) {
        if(.p_day(gate$known_day)>known) gate <- NULL
        else {
          start <- .p_day(gate$valid_from)
          mode_ready <- max(mode_ready,start)
          if(!is.null(gate$valid_to)) {
            .p_check(.p_day(gate$valid_to)>start,"ERR_GATE_WINDOW")
            mode_end <- min(mode_end,gate$valid_to)
          }
          gate <- gate$status
        }
      }
      .p_check(is.null(gate)||.ec_bool(gate),"ERR_MODE_QUALIFICATION")
      if(identical(gate,FALSE) || mode_ready>mode_end-span) next
      for(t in seq.int(mode_ready,mode_end-span)) {
        if(is.null(gate)) {
          if(is.null(fixed)||t==fixed) unresolved[[k]] <- unique(c(unresolved[[k]],id))
          next
        }
        if(!is.null(fixed) && t!=fixed) next
        opts[[length(opts)+1L]] <- list(mode=id,start=t,finish=t+span,loads=loads,cost=cost,rank=match(id,mode_ids))
      }
    }
    if(length(opts)) {
      field <- function(name) vapply(opts,"[[",0.0,name)
      opts <- opts[order(field("start"),field("finish"),field("cost"),field("rank"),method="radix")]
    }
    options[[k]] <- opts
  }

  replay <- function(plan) {
    stock <- supply
    load <- lapply(cap,function(v) numeric(horizon))
    for(k in names(plan)) {
      m <- plan[[k]]
      span <- seq.int(m$start+1,m$finish)
      for(r in names(m$loads)) load[[r]][span] <- .p_limit(load[[r]][span]+m$loads[[r]])
      use <- seq.int(m$start+1,horizon)
      parts <- if(k==launch && length(withdrawals)) withdrawals[[as.character(m$start)]] else needs[[k]]
      for(p in names(parts)) stock[[p]][use] <- .p_limit(stock[[p]][use]-parts[[p]])
    }
    list(stock=stock,load=load)
  }
  periods <- if(at<horizon) lapply(seq.int(at,horizon-1,by=period_days),function(t)
    seq.int(t+1,min(t+period_days,horizon))) else list()
  audit <- function(plan,model) {
    daily <- replay(plan)
    if(any(unlist(daily$stock,use.names=FALSE)<0)) return(FALSE)
    if(identical(model,"aggregate_capacity")) return(all(vapply(names(cap),function(r)
      all(vapply(periods,function(ix) sum(daily$load[[r]][ix])<=sum(cap[[r]][ix]),FALSE)),FALSE)))
    identical(model,"material_mrp") || all(vapply(names(cap),function(r) all(daily$load[[r]]<=cap[[r]]),FALSE))
  }
  temporal <- function(k,m,plan) {
    preds <- unlist(tasks[[k]]$predecessors,use.names=FALSE)
    all(vapply(preds,function(p) !is.null(plan[[p]]) && plan[[p]]$finish<=m$start,FALSE))
  }
  dates <- function(plan) {
    vapply(orders,function(v) max(vapply(v$operations,function(k) {
      if(!is.null(completed[[k]])) completed[[k]] else plan[[k]]$finish
    },0.0)),0.0)
  }
  penalty <- function(k,t) {
    v <- orders[[k]]
    x <- .p_limit(max(0,t-v$due_day)*v$rate)
    if(is.null(v$cap)) x else min(v$cap,x)
  }
  rank_plan <- function(plan) {
    finishes <- dates(plan)
    obj <- sum(vapply(plan,"[[",0.0,"cost")) + sum(vapply(names(finishes),function(k) penalty(k,finishes[[k]]),0.0))
    c(.p_limit(obj),if(candidate %in% names(finishes)) finishes[[candidate]] else 0,sum(finishes),
      unlist(lapply(plan[ids],function(m) c(m$start,m$finish,m$rank)),use.names=FALSE))
  }
  less <- function(a,b) {diff <- which(a!=b); length(diff)>0 && a[diff[1]]<b[diff[1]]}
  describe <- function(plan,status,optimal,visited=NULL) {
    .p_check(setequal(names(plan),ids) && all(vapply(names(plan),function(k)
        temporal(k,plan[[k]],plan) && any(vapply(options[[k]],identical,FALSE,plan[[k]])),FALSE)),"ERR_SOLUTION_CHECK")
    daily <- replay(plan)
    .p_check(!any(unlist(daily$stock,use.names=FALSE)<0),"ERR_SOLUTION_CHECK")
    over <- list()
    for(r in .p_sort(names(cap))) {
      for(i in which(daily$load[[r]]>cap[[r]])) {
        over[[length(over)+1L]] <- list(resource=r,day=i-1L,used=.p_txt(daily$load[[r]][i]),capacity=.p_txt(cap[[r]][i]))
      }
    }
    finishes <- dates(plan)
    trades <- schedule <- .oc_empty()
    fines <- 0
    for(k in names(finishes)) {
      t <- finishes[[k]]
      p <- penalty(k,t)
      trades[[k]] <- list(finish_day=t,late_days=max(0,t-orders[[k]]$due_day),penalty=.p_txt(p))
      fines <- .p_limit(fines+p)
    }
    for(k in ids) schedule[[k]] <- plan[[k]][c("mode","start","finish")]
    direct <- if(candidate %in% names(orders)) incremental else 0
    cost <- sum(vapply(plan,"[[",0.0,"cost"))
    trace <- function(v) as.list(vapply(v[seq_along(v)>at],.p_txt,""))
    result <- list(status=status,optimal=optimal,physical_feasible=!length(over),overloads=over,orders=trades,schedule=schedule,
                   mode_cost=.p_txt(cost),penalty=.p_txt(fines),candidate_cost=.p_txt(direct),
                   relevant_cost=.p_txt(cost+fines+direct),material_balance=lapply(daily$stock,trace),resource_used=lapply(daily$load,trace))
    if(!is.null(visited)) result$visited_nodes <- visited
    result
  }

  dispatch <- function(rule) {
    plan <- .oc_empty()
    for(k in sequence) if(!is.null(tasks[[k]]$fixed_start) && length(options[[k]])==1)
      plan[[k]] <- options[[k]][[1L]]
    if(!audit(plan,"fine")) return(NULL)
    if(at<horizon) for(t in seq.int(at,horizon-1L)) repeat {
      chosen <- NULL
      for(k in sequence) {
        if(!is.null(plan[[k]])) next
        for(m in options[[k]]) {
          if(m$start!=t || !temporal(k,m,plan)) next
          if(any(vapply(names(plan),function(j) k %in% tasks[[j]]$predecessors && m$finish>plan[[j]]$start,FALSE))) next
          trial <- plan; trial[[k]] <- m
          if(!audit(trial,"fine")) next
          v <- orders[[owner[[k]]]]
          priority <- switch(rule,FIFO=v$release_day,EDD=v$due_day,SPT=m$finish-t)
          priority <- c(as.integer(is.null(tasks[[k]]$fixed_start)),priority,match(k,ids))
          if(is.null(chosen) || less(priority,chosen$priority)) chosen <- list(k=k,m=m,priority=priority)
          break
        }
      }
      if(is.null(chosen)) break
      plan[[chosen$k]] <- chosen$m
    }
    if(!setequal(names(plan),ids) || !all(vapply(names(plan),function(k) temporal(k,plan[[k]],plan),FALSE))) return(NULL)
    plan
  }
  rules <- c("FIFO","EDD","SPT")
  heuristics <- stats::setNames(lapply(rules,dispatch),rules)
  exact <- function(model) {
    best <- key <- NULL
    for(p in heuristics) if(!is.null(p)) {
      candidate_rank <- rank_plan(p)
      if(is.null(key) || less(candidate_rank,key)) {key <- candidate_rank; best <- p}
    }
    visited <- 0
    limited <- FALSE
    cheapest <- vapply(options,function(opts) if(length(opts)) min(vapply(opts,"[[",0.0,"cost")) else 0,0.0)
    earliest <- vapply(options,function(opts) if(length(opts)) min(vapply(opts,"[[",0.0,"finish")) else horizon,0.0)
    signature <- lapply(options,function(opts) {
      if(!length(opts)) return(c(horizon,horizon,0))
      field <- function(name) vapply(opts,"[[",0.0,name)
      first <- opts[[order(field("start"),field("finish"),field("rank"),method="radix")[1]]]
      c(first$start,first$finish,first$rank)
    })
    bound <- function(plan) {
      ends <- vapply(orders,function(v) max(vapply(v$operations,function(j) {
        if(!is.null(completed[[j]])) completed[[j]] else if(!is.null(plan[[j]])) plan[[j]]$finish else earliest[[j]]
      },0.0)),0.0)
      cost <- sum(vapply(ids,function(k) if(is.null(plan[[k]])) cheapest[[k]] else plan[[k]]$cost,0.0))
      cost <- .p_limit(cost+sum(vapply(names(ends),function(k) penalty(k,ends[[k]]),0.0)))
      c(cost,if(candidate %in% names(ends)) ends[[candidate]] else 0,sum(ends),
        unlist(lapply(ids,function(k) {
          m <- plan[[k]]
          if(is.null(m)) signature[[k]] else c(m$start,m$finish,m$rank)
        }),use.names=FALSE))
    }
    # Keep one frame per depth, so the exact search does not use R's call stack.
    frames <- list(list(plan=.oc_empty(),next_choice=0L))
    while(length(frames)) {
      d <- length(frames)
      frame <- frames[[d]]
      plan <- frame$plan
      if(frame$next_choice==0L) {
        if(visited>=limit) {limited <- TRUE; break}
        visited <- visited+1
        if(!is.null(key) && !less(bound(plan),key)) {frames[[d]] <- NULL; next}
        if(length(plan)==length(sequence)) {
          key <- rank_plan(plan); best <- plan; frames[[d]] <- NULL; next
        }
        frame$next_choice <- 1L
      }
      k <- sequence[length(plan)+1L]
      if(frame$next_choice>length(options[[k]])) {frames[[d]] <- NULL; next}
      m <- options[[k]][[frame$next_choice]]
      frame$next_choice <- frame$next_choice+1L
      frames[[d]] <- frame
      if(!temporal(k,m,plan)) next
      plan[[k]] <- m
      if(audit(plan,model)) frames[[d+1L]] <- list(plan=plan,next_choice=0L)
    }
    if(is.null(best)) return(list(status=if(limited) "NOT_SOLVED" else "INFEASIBLE",optimal=FALSE,visited_nodes=visited))
    state <- if(model!="fine") {if(limited) "RELAXED_INCUMBENT" else "RELAXED_OPTIMAL"} else {if(limited) "FEASIBLE" else "OK"}
    answer <- describe(best,state,!limited,visited)
    if(model=="aggregate_capacity") {
      loads <- replay(best)$load
      answer$periods <- lapply(periods,function(ix) list(start=min(ix)-1L,end=max(ix),
        resources=stats::setNames(lapply(names(cap),function(r) list(capacity=.p_txt(sum(cap[[r]][ix])),
          used=.p_txt(sum(loads[[r]][ix])))),names(cap))))
    }
    answer
  }
  out <- lapply(heuristics,function(p) if(is.null(p)) list(status="HEURISTIC_DEAD_END",optimal=FALSE) else describe(p,"FEASIBLE",FALSE))
  for(model in c("fine","material_mrp","aggregate_capacity")) out[[model]] <- exact(model)
  if(length(unresolved)) for(rule in names(out)) {
    v <- out[[rule]]
    v$unresolved_modes <- lapply(unresolved,function(ids) as.list(.p_sort(ids)))
    if(rule %in% c("fine","material_mrp","aggregate_capacity")) {
      v$optimal_among_qualified <- v$optimal
      v$optimal <- FALSE
      v$status <- if(is.null(v$schedule)) "UNDETERMINED" else "CONDITIONAL"
    }
    out[[rule]] <- v
  }
  out
}
