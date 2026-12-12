# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.pr_cleared <- function(operations,gates,known_at,planning_day=NULL) {
  tasks <- .p_named(operations)
  .p_check(all(names(gates) %in% names(tasks)),"ERR_OPERATION_GATE")
  flags <- stats::setNames(rep(NA,length(tasks)),names(tasks))
  for (k in names(tasks)) {
    gate <- gates[[k]]
    job <- tasks[[k]]
    if(!is.null(planning_day) && is.null(job$fixed_start)) job$ready_day <- max(.p_day(job$ready_day),.p_day(planning_day))
    if (is.list(gate) && !is.null(gate)) {
      .p_check(!is.null(known_at),"ERR_KNOWLEDGE_CUTOFF")
      visible <- .p_day(gate$known_day)<=.p_day(known_at)
      flag <- if (visible) gate$status else NULL
      if (visible) {
        begin <- .p_day(gate$valid_from)
        until <- gate$valid_to
        .p_check(is.null(until) || .p_day(until)>begin,"ERR_GATE_WINDOW")
        job$ready_day <- max(.p_day(job$ready_day),begin)
        if (!is.null(until)) job$latest_finish <- if(is.null(job$latest_finish)) until else min(.p_day(job$latest_finish),until)
      }
    } else flag <- gate
    .p_check(is.null(flag) || identical(flag,TRUE) || identical(flag,FALSE),"ERR_OPERATION_GATE")
    if (!is.null(flag)) flags[k] <- flag
    tasks[[k]] <- job
  }
  if (any(flags==FALSE,na.rm=TRUE)) return(list(status="BLOCK",code="ERR_OPERATION_GATE"))
  if (anyNA(flags)) return(list(status="UNDETERMINED",code="ERR_UNKNOWN_GATE"))
  list(jobs=tasks)
}

.pr_ctp <- function(operations,capacities,material_demand,opening,receipts,gates,completion_operations,
                    alternatives,known_at,planning_day=NULL) {
  if(any(vapply(receipts,function(r) "known_day" %in% names(r),FALSE))) {
    .p_check(!is.null(known_at),"ERR_KNOWLEDGE_CUTOFF")
    if(is.null(planning_day)) planning_day <- .p_day(known_at)
    receipts <- Filter(function(r) !"known_day" %in% names(r) || .p_day(r$known_day)<=.p_day(known_at),receipts)
  }
  base <- .pr_cleared(operations,gates,known_at,planning_day)
  if (!is.null(base$status)) return(base)
  if (is.null(alternatives)) return(.c_calendar(base$jobs,capacities,material_demand,opening,receipts,completion_operations))
  .p_check(is.null(completion_operations),"ERR_ROUTE_TARGETS")
  .p_check(all(names(material_demand) %in% names(base$jobs)),"ERR_ROUTE_MATERIALS")
  options <- .p_named(alternatives)
  .p_check(length(options)>0L,"ERR_NO_ROUTES")
  outcomes <- stats::setNames(list(),character())
  selected <- NULL
  best <- NULL
  for (route in .p_sort(names(options))) {
    r <- options[[route]]
    qualified <- r$qualified
    .p_check(is.null(qualified) || identical(qualified,TRUE) || identical(qualified,FALSE),"ERR_ROUTE_QUALIFICATION")
    if (!isTRUE(qualified)) {
      outcomes[[route]] <- list(status=if(is.null(qualified)) "UNDETERMINED" else "BLOCK")
      next
    }
    extra <- .pr_cleared(r$operations,r$gates,known_at,planning_day)
    if (!is.null(extra$status)) {
      outcomes[[route]] <- list(status=extra$status)
      next
    }
    ids <- names(extra$jobs)
    .p_check(length(ids)>0L && !any(ids %in% names(base$jobs)),"ERR_ROUTE_OPERATION_ID")
    target <- if (is.null(r$completion_operations)) ids else unlist(r$completion_operations,use.names=FALSE)
    .p_check(length(target)>0L && all(target %in% ids),"ERR_ROUTE_TARGETS")
    .p_check(all(names(r$material_demand) %in% ids),"ERR_ROUTE_MATERIALS")
    needs <- c(material_demand,r$material_demand)
    for (kit in r$kits) {
      op <- .p_id(kit$operation)
      .p_check(op %in% ids,"ERR_ROUTE_MATERIALS")
      bill <- bom_explode(kit$root,kit$qty,kit$edges,as_of=kit$as_of,known_at=known_at)
      if (bill$status!="OK") return(list(status=bill$status,code=bill$value$code))
      issue <- .p_map(needs[[op]],.p_dec)
      for (m in names(bill$value$leaf_requirements))
        issue[[m]] <- .p_limit(.c_get(issue,m)+.p_dec(bill$value$leaf_requirements[[m]]))
      needs[[op]] <- lapply(issue,.p_txt)
    }
    cost <- .p_dec(r$cost)
    plan <- .c_calendar(c(base$jobs,extra$jobs),capacities,needs,opening,receipts,target)
    status <- if(is.null(plan$status)) "OK" else plan$status
    if (status=="OK") {
      outcomes[[route]] <- list(status=status,finish_day=plan$finish_day,cost=.p_txt(cost))
      if (is.null(best) || plan$finish_day<best$finish || (plan$finish_day==best$finish && cost<best$cost)) {
        selected <- route
        best <- list(finish=plan$finish_day,cost=cost,schedule=plan$schedule)
      }
    } else if (status %in% c("UNAVAILABLE","NOT_SOLVED","INFEASIBLE")) outcomes[[route]] <- list(status=status)
    else return(plan)
  }
  states <- vapply(outcomes,"[[","","status")
  if (is.null(selected)) return(list(status=intersect(c("NOT_SOLVED","UNAVAILABLE","UNDETERMINED",
                "INFEASIBLE","BLOCK"),states)[1L],selected=NULL,alternatives=outcomes,optimal_among_qualified=FALSE))
  unknown <- any(states %in% c("UNAVAILABLE","NOT_SOLVED","UNDETERMINED"))
  list(status=if(unknown) "CONDITIONAL" else "OK",selected=selected,finish_day=best$finish,cost=.p_txt(best$cost),
       schedule=best$schedule,alternatives=outcomes,optimal_among_qualified=!any(states %in% c("UNAVAILABLE","NOT_SOLVED")))
}

.pr_dated_portfolio <- function(supply,orders,horizon_day,receipts,commitments,protected,model_instance,original=NULL) {
  horizon <- .p_day(horizon_day)
  .p_check(horizon<=100000L,"ERR_HORIZON_LIMIT")
  opening <- .p_map(supply,.p_dec)
  protection <- .p_map(protected,.p_dec)
  movements <- list()
  dates <- list()
  arrival <- as.integer(unlist(original,use.names=FALSE))
  seen <- character()
  for (side in c(1L,-1L)) for (e in if(side==1L) receipts else commitments) {
    if (!is.null(e$id)) {
      id <- .p_id(e$id)
      .p_check(!id %in% seen,"ERR_DUPLICATE_MOVEMENT")
      seen <- c(seen,id)
    }
    t <- .p_day(e$day)
    .p_check(t<=horizon)
    p <- .p_id(e$pool)
    if (is.null(movements[[p]])) movements[[p]] <- numeric(horizon+1L)
    movements[[p]][t+1L] <- .p_limit(movements[[p]][t+1L]+side*.p_dec(e$qty))
    dates[[p]] <- unique(c(dates[[p]],t))
    if (side==1L) arrival <- unique(c(arrival,t))
  }
  ord <- .p_named(orders)
  ids <- .p_sort(names(ord))
  options <- list()
  by_order <- list()
  tier <- vapply(ord,function(r) .p_day(r$tier),0L)
  margin <- vapply(ord,function(r) .p_dec(r$margin,FALSE),0)
  required <- ids[vapply(ord[ids],function(r) {
    .p_check(identical(r$mandatory,TRUE) || identical(r$mandatory,FALSE))
    r$mandatory
  },TRUE)]
  unknown <- character()
  pools <- unique(c(names(opening),names(protection),names(movements)))
  for (k in ids) {
    r <- ord[[k]]
    lo <- if(is.null(r$earliest_day)) 0L else .p_day(r$earliest_day)
    hi <- if(is.null(r$latest_day)) horizon else .p_day(r$latest_day)
    .p_check(lo<=hi && hi<=horizon)
    times <- sort(unique(c(lo,arrival[arrival>=lo & arrival<=hi])))
    if (!is.null(r$fixed_day)) {
      times <- .p_day(r$fixed_day)
      .p_check(times>=lo && times<=hi,"ERR_FIXED_DATE")
    }
    due <- .p_day(r$due_day)
    rate <- .p_dec(r$daily_penalty)
    fee <- .p_dec(.mb_value(r$reschedule_cost,0))
    configs <- if (is.null(r$alternatives)) list(list(id="standard",cost=0,requirements=r$requirements,qualified=TRUE)) else r$alternatives
    configs <- .p_named(configs)
    for (cfg in .p_sort(names(configs))) {
      alt <- configs[[cfg]]
      .p_check(is.null(alt$qualified) || identical(alt$qualified,TRUE) || identical(alt$qualified,FALSE),"ERR_ROUTE_QUALIFICATION")
      if (!isTRUE(alt$qualified)) {
        if (is.null(alt$qualified)) unknown <- unique(c(unknown,k))
        next
      }
      cost <- .p_dec(alt$cost)
      use <- .p_map(alt$requirements,.p_dec)
      pools <- unique(c(pools,names(use)))
      split <- .mb_value(alt$split_delivery,r$split_delivery)
      parts <- list()
      choices <- times
      if (!is.null(split)) {
        .p_check(is.null(split$accepted) || .ec_bool(split$accepted),"ERR_SPLIT_APPROVAL")
        if (is.null(split$accepted)) unknown <- unique(c(unknown,k))
        if (!isTRUE(split$accepted)) next
        totals <- list()
        previous <- -1
        for (part in split$installments) {
          when <- .p_day(part$day)
          .p_check(when>=lo && when<=hi && when>previous,"ERR_SPLIT_DATE")
          previous <- when
          loads <- .p_map(part$requirements,.p_dec)
          .p_check(length(loads)>0 && all(unlist(loads)>0),"ERR_SPLIT_QUANTITY")
          for (p in names(loads)) totals[[p]] <- .p_limit(.c_get(totals,p)+loads[[p]])
          parts[[length(parts)+1L]] <- list(day=when,requirements=loads)
        }
        .p_check(length(parts)>=2L && setequal(names(totals),names(use)) &&
                 all(vapply(names(use),function(p) totals[[p]]==use[[p]],FALSE)),"ERR_SPLIT_QUANTITY")
        .p_check(is.null(r$fixed_day) || previous==r$fixed_day,"ERR_FIXED_DATE")
        choices <- previous
      }
      for (t in choices) {
        v <- paste0("v",length(options)+1L)
        options[[v]] <- list(order=k,day=t,route=cfg,cost=cost,penalty=.p_limit(rate*max(0,t-due)),
                             compensation=if (k %in% names(original) && t!=original[[k]]) fee else 0,use=use,parts=parts)
        by_order[[k]] <- c(by_order[[k]],v)
      }
    }
  }
  empty <- stats::setNames(list(),character())
  baseline <- empty
  for (p in .p_sort(pools)) {
    events <- movements[[p]]
    if (is.null(events)) events <- numeric(horizon+1L)
    baseline[[p]] <- .p_limit(.c_get(opening,p)+cumsum(events))
    if (min(baseline[[p]])<.c_get(protection,p))
      return(list(status="VIOLATION",code="ERR_EXISTING_PROTECTION_SHORTFALL",pool=p))
  }
  absent <- setdiff(required,names(by_order))
  if (length(absent)) return(list(status=if(all(absent %in% unknown)) "UNDETERMINED" else "INFEASIBLE",
                                  code="ERR_MANDATORY_ROUTE"))
  vars <- names(options)
  terms <- function(vars,values) unname(lapply(which(values!=0),function(i)
    list(var_id=vars[i],coefficient=.p_txt(values[i]))))
  rows <- list()
  goals <- list()
  row <- function(id,terms,upper,unit,origin)
    rows[[length(rows)+1L]] <<- list(id=id,lower=NULL,upper=.p_txt(upper),unit=unit,origin=origin,terms=terms)
  goal <- function(id,terms,unit)
    goals[[length(goals)+1L]] <<- list(id=id,sense="max",constant="0",lock_tolerance="0",unit=unit,terms=terms)
  for (k in ids) {
    choices <- by_order[[k]]
    row(paste0("one:",k),terms(choices,rep(1e6,length(choices))),1e6,"order","One complete delivery per order")
    if(k %in% required) row(paste0("mandatory:",k),terms(choices,rep(-1e6,length(choices))),-1e6,
                             "order","A required order must ship")
  }
  ship <- vapply(options,"[[",0L,"day")
  for (p in .p_sort(pools)) {
    loads <- vapply(options,function(o) .c_get(o$use,p),0)
    if (!any(loads>0)) next
    split_ids <- which(vapply(options,function(o) length(o$parts)>0,FALSE))
    extra_days <- unlist(lapply(options[split_ids],function(o) lapply(o$parts,"[[","day")))
    for (t in sort(unique(c(ship[loads>0],dates[[p]],extra_days)))) {
      cumulative <- loads*(ship<=t)
      for (i in split_ids) cumulative[i] <- sum(vapply(options[[i]]$parts,function(part)
          if (part$day<=t) .c_get(part$requirements,p) else 0,0))
      row(paste0("balance:",t,":",p),terms(vars,cumulative),baseline[[p]][t+1L]-.c_get(protection,p),
          "material unit",paste("Protected cumulative stock of",p))
    }
  }
  option_order <- vapply(options,"[[","","order")
  if (!is.null(original)) {
    old_ids <- names(original)
    old_tiers <- sort(unique(tier[old_ids]))
    for (level in old_tiers) {
      take <- vars[option_order %in% old_ids[tier[old_ids]==level]]
      goal(paste0("retain:",level),terms(take,rep(1e6,length(take))),"order")
    }
    for (level in old_tiers) {
      take <- vars[option_order %in% old_ids[tier[old_ids]==level]]
      shift <- vapply(options[take],function(o) abs(o$day-original[[o$order]]),0)
      goal(paste0("retain-date:",level),terms(take[shift==0],rep(1e6,sum(shift==0))),"order")
      goal(paste0("shift:",level),terms(take,-shift*1e6),"day")
    }
  }
  for (level in sort(unique(tier))) {
    choices <- vars[tier[option_order]==level]
    goal(paste0("tier:",level),terms(choices,rep(1e6,length(choices))),"order")
  }
  net <- vapply(options,function(o) margin[o$order]-o$cost-o$penalty-o$compensation,0)
  goal("net-margin",terms(vars,net),"currency")
  for (k in ids) goal(paste0("order:",k),terms(by_order[[k]],rep(1e6,length(by_order[[k]]))),"order")
  for (k in ids) {
    choices <- by_order[[k]]
    local <- options[choices]
    seq <- order(vapply(local,"[[",0L,"day"),vapply(local,"[[","","route"),method="radix")
    goal(paste0("dispatch:",k),terms(choices[seq],-(seq_along(choices)-1)*1e6),"preference rank")
  }
  model <- list(schema_version=1L,model_id="dated-complete-order-allocation-v1",method_id="allocation.optimize",
                context_id="dated-net-pool-balances",variables=lapply(vars,function(v)
                  list(id=v,kind="B",lower="0",upper="1",unit="order")),constraints=rows,objectives=goals)
  selected <- character()
  if(length(vars)) {
    solution <- .p_binary_select(model)
    if(is.null(solution)) return(list(status=if(any(required %in% unknown)) "UNDETERMINED" else "INFEASIBLE",
                                      code="ERR_HARD_COMMITMENTS_INFEASIBLE"))
    if(!is.null(solution$status)) return(solution)
    selected <- solution$selected
  }
  delivered <- empty
  used <- lapply(baseline,function(x) numeric(length(x)))
  sums <- c(margin=0,cost=0,penalty=0,compensation=0)
  detail <- any(vapply(orders,function(row) "reschedule_cost" %in% names(row),FALSE))
  counts <- stats::setNames(rep(0L,length(unique(tier))),as.character(sort(unique(tier))))
  for (v in selected) {
    o <- options[[v]]
    k <- o$order
    .p_check(is.null(delivered[[k]]),"ERR_SOLUTION_CHECK")
    delivered[[k]] <- list(day=o$day,configuration=o$route,penalty=.p_txt(o$penalty),option_cost=.p_txt(o$cost))
    if (detail) delivered[[k]]$reschedule_cost <- .p_txt(o$compensation)
    shipments <- o$parts
    if (length(shipments)) {
      delivered[[k]]$installments <- lapply(shipments,function(part)
        list(day=part$day,requirements=lapply(part$requirements,.p_txt)))
    } else shipments <- list(list(day=o$day,requirements=o$use))
    for (part in shipments) for (p in names(part$requirements)) {
      index <- part$day+1L
      used[[p]][index] <- .p_limit(used[[p]][index]+part$requirements[[p]])
    }
    counts[as.character(tier[k])] <- counts[as.character(tier[k])]+1L
    sums <- .p_limit(sums+c(unname(margin[k]),o$cost,o$penalty,o$compensation))
  }
  .p_check(all(required %in% names(delivered)),"ERR_SOLUTION_CHECK")
  remaining <- empty
  for (p in names(baseline)) {
    stock <- baseline[[p]]-cumsum(used[[p]])
    .p_check(all(stock>=.c_get(protection,p)),"ERR_SOLUTION_CHECK")
    remaining[[p]] <- .c_texts(stock)
  }
  out <- list(status=if(length(unknown)) "CONDITIONAL" else "OK",selected=as.list(.p_sort(names(delivered))),
              deliveries=delivered,remaining=remaining,margin=.p_txt(sums[1]),option_cost=.p_txt(sums[2]),
              penalty=.p_txt(sums[3]),net_margin=.p_txt(sums[1]-sums[2]-sums[3]-sums[4]),
              fulfilled_orders_by_tier=as.list(counts),unresolved_orders=as.list(.p_sort(unknown)))
  if (detail) out$reschedule_cost <- .p_txt(sums[4])
  if (model_instance && length(vars)) {
    out$model_instance <- model
    out$decision_variables <- lapply(options,function(o) list(order=o$order,day=o$day,configuration=o$route))
  }
  out
}

.pr_requirements <- function(requirements,evidence,as_of,known_at,execution_until,responsibilities,detail) {
  at <- .p_day(as_of)
  known <- .p_day(known_at)
  until <- if(is.null(execution_until)) as.double(at)+1 else .p_day(execution_until)
  .p_check(until>at && (identical(detail,TRUE) || identical(detail,FALSE)),"ERR_GATE_WINDOW")
  owners <- .p_map(responsibilities,.p_id)
  records <- list()
  rows <- .p_named(evidence)
  for (id in names(rows)) {
    r <- rows[[id]]
    if (.p_day(r$known_day)>known) next
    fact <- if(is.null(r$fact_id)) id else .p_id(r$fact_id)
    lo <- .p_day(r$valid_from)
    hi <- if(is.null(r$valid_to)) Inf else .p_day(r$valid_to)
    .p_check(hi>lo,"ERR_GATE_WINDOW")
    .p_check(is.null(r$status) || identical(r$status,TRUE) || identical(r$status,FALSE))
    records[[fact]] <- c(records[[fact]],list(list(id=id,lo=lo,hi=hi,flag=if(is.null(r$status)) NA else r$status)))
  }
  statuses <- facts <- refs <- stats::setNames(list(),character())
  visit <- function(node) {
    if(is.character(node) && length(node)==1L) {
      key <- .p_id(node)
      data <- records[[key]]
      intervals <- Filter(function(r) r$lo<until && r$hi>at,data)
      refs[[key]] <<- as.list(.p_sort(vapply(intervals,"[[","","id")))
      lo <- vapply(data,"[[",0,"lo")
      hi <- vapply(data,"[[",0,"hi")
      flags <- vapply(data,"[[",TRUE,"flag")
      times <- sort(unique(c(at,lo[lo>at & lo<until],hi[hi>at & hi<until])))
      parts <- vapply(times,function(t) {
        active <- flags[lo<=t & t<hi]
        if (TRUE %in% active && FALSE %in% active) "REVIEW" else if(FALSE %in% active) "BLOCK"
        else if(TRUE %in% active) "PASS" else if(length(active) || !TRUE %in% flags) "UNDETERMINED" else "BLOCK"
      },"")
      status <- intersect(c("BLOCK","REVIEW","UNDETERMINED","PASS"),parts)[1L]
      statuses[[key]] <<- status
      facts[key] <<- list(if(status=="PASS") TRUE else if(status=="BLOCK") FALSE else NULL)
      return(list(status=status,actions=if(status=="PASS") character() else key))
    }
    .p_check(is.list(node) && length(node)==1L && names(node) %in% c("all","any") && length(node[[1]])>0L)
    children <- lapply(node[[1]],visit)
    priority <- if(names(node)=="all") c("BLOCK","REVIEW","UNDETERMINED","PASS") else c("PASS","REVIEW","UNDETERMINED","BLOCK")
    status <- intersect(priority,vapply(children,"[[","","status"))[1L]
    list(status=status,actions=if(status=="PASS") character() else unique(unlist(lapply(children,"[[","actions"))))
  }
  result <- visit(requirements)
  out <- list(status=result$status,facts=facts)
  if (detail || !is.null(responsibilities) || !is.null(execution_until)) {
    out$fact_statuses <- statuses
    out$actions <- lapply(.p_sort(result$actions),function(k) list(fact=k,status=statuses[[k]],
                         responsible_party=owners[[k]],evidence_ids=refs[[k]]))
  }
  out
}
