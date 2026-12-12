# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.c_calendar <- function(operations, capacities, material_demand = list(), opening = list(), receipts = list(), completion_operations = NULL, budgets = NULL) {
  tasks <- .p_named(operations)
  objective <- if (is.null(completion_operations)) names(tasks) else vapply(completion_operations,.p_id,"")
  .p_check(all(objective %in% names(tasks)) && !anyDuplicated(objective) && (!length(tasks) || length(objective)>0L))
  empty <- stats::setNames(list(), character())
  limits <- .p_map(budgets,.p_dec)
  spent <- lapply(limits,function(x) 0)
  budget_balance <- function() {
    if (!length(limits)) return(list())
    balance <- lapply(names(limits),function(k)
      list(used=.p_txt(spent[[k]]),remaining=.p_txt(limits[[k]]-spent[[k]])))
    list(budget_balance=stats::setNames(balance,names(limits)))
  }
  if (!length(tasks)) return(c(list(schedule = empty, finish_day = 0L, optimal = TRUE), budget_balance()))
  .p_check(length(capacities) > 0L)
  horizon <- length(capacities[[1]])
  cap <- .p_map(capacities, function(x) .c_vec(x, horizon))
  needs <- .p_map(material_demand, function(x) .p_map(x, .p_dec))
  .p_check(all(names(needs) %in% names(tasks)))
  stock <- .p_map(opening, function(x) rep(.p_dec(x), horizon))
  for (r in .p_named(receipts)) {
    day <- .p_day(r$day)
    mat <- .p_id(r$material)
    qty <- .p_dec(r$qty)
    if (is.null(stock[[mat]])) stock[[mat]] <- numeric(horizon)
    if (day < horizon) stock[[mat]][(day+1L):horizon] <- .p_limit(stock[[mat]][(day+1L):horizon] + qty)
  }
  preds <- lapply(tasks, function(t) vapply(t$predecessors, .p_id, ""))
  .p_check(all(unlist(preds, use.names = FALSE) %in% names(tasks)) &&
             !any(vapply(preds, anyDuplicated, 0L)))
  .p_topology(preds, "ERR_PROJECT_CYCLE")
  choices <- list()
  groups <- list()
  impossible <- list(status = "INFEASIBLE", code = "ERR_NO_FEASIBLE_SCHEDULE")
  for (id in .p_sort(names(tasks))) {
    operation <- tasks[[id]]
    modes <- .p_named(operation$modes)
    ready <- .p_day(operation$ready_day)
    latest <- if(is.null(operation$latest_finish)) horizon else min(horizon,.p_day(operation$latest_finish))
    fixed <- if (is.null(operation$fixed_start)) NULL else .p_day(operation$fixed_start)
    target <- operation$fixed_mode
    .p_check(is.null(target) || target %in% names(modes))
    for (mode in modes[.p_sort(names(modes))]) {
      dur <- .p_day(mode$duration)
      .p_check(dur > 0L)
      loads <- .p_map(mode$loads, .p_dec)
      .p_check(all(names(loads) %in% names(cap)))
      amounts <- .p_map(mode$budget_use,.p_dec)
      .p_check(all(names(amounts) %in% names(limits)),"ERR_UNKNOWN_BUDGET")
      if ((!is.null(target) && mode$id != target) || ready + as.double(dur) > latest) next
      days <- if (is.null(fixed)) seq.int(ready, latest-dur) else fixed
      for (t in days) {
        end <- t + as.double(dur)
        if (t < ready || end > latest) next
        consumed <- (t+1L):end
        if (any(vapply(names(loads), function(k) any(cap[[k]][consumed] < loads[[k]]), TRUE))) next
        i <- length(choices)+1L
        choices[[i]] <- list(id = id, mode = mode$id, start = t, finish = end, loads = loads, budget_use = amounts)
        groups[[id]] <- c(groups[[id]], i)
      }
    }
    if (!length(groups[[id]])) return(impossible)
  }
  n <- length(choices)
  rows <- list()
  rhs <- numeric()
  dirs <- character()
  add <- function(row, sign, bound) {
    rows[[length(rows)+1L]] <<- row
    rhs <<- c(rhs, bound)
    dirs <<- c(dirs, sign)
  }
  starts <- vapply(choices, "[[", 0, "start")
  ends <- vapply(choices, "[[", 0, "finish")
  zeros <- numeric(n + 1L)
  for (id in names(tasks)) {
    own <- groups[[id]]
    row <- zeros
    row[own] <- 1
    add(row, "=", 1)
    if (id %in% objective) {
      row[own] <- ends[own]
      row[n+1L] <- -1
      add(row, "<=", 0)
    }
    for (before in preds[[id]]) {
      row <- zeros
      row[groups[[before]]] <- ends[groups[[before]]]
      row[own] <- -starts[own]
      add(row, "<=", 0)
    }
  }
  materials <- unique(unlist(lapply(needs, names), use.names = FALSE))
  for (t in seq_len(horizon)-1L) {
    for (r in names(cap)) {
      load <- vapply(choices, function(ch) if (ch$start <= t && t < ch$finish) .c_get(ch$loads,r) else 0, 0)
      if (any(load != 0)) add(c(load/1e6,0), "<=", cap[[r]][t+1L]/1e6)
    }
    for (m in materials) {
      # Cumulative demand is greatest at the end of each constant-supply interval.
      balance <- stock[[m]]
      if (t+1L < horizon && (is.null(balance) || balance[t+2L]==balance[t+1L])) next
      take <- vapply(choices, function(ch) if (ch$start <= t) .c_get(needs[[ch$id]],m) else 0, 0)
      avail <- if (is.null(stock[[m]])) 0 else stock[[m]][t+1L]
      if (any(take != 0)) add(c(take/1e6,0), "<=", avail/1e6)
    }
  }
  for (k in names(limits)) {
    take <- vapply(choices,function(ch) .c_get(ch$budget_use,k),0)
    if (any(take != 0)) add(c(take/1e6,0),"<=",limits[[k]]/1e6)
  }
  mat <- do.call(rbind, rows)
  obj <- zeros
  obj[n+1L] <- 1
  fit <- lpSolve::lp("min", obj, mat, dirs, rhs, binary.vec = seq_len(n), int.vec = n+1L)
  if (fit$status == 2L) return(impossible)
  if (fit$status != 0L) return(list(status = "NOT_SOLVED", code = "ERR_SCHEDULE_SOLVER"))
  x <- round(fit$solution)
  .p_check(max(abs(x - fit$solution)) < 1e-6 && all(x[seq_len(n)] %in% 0:1), "ERR_SOLUTION_CHECK")
  # Replay chosen operations from scratch using the exact six-place quantity grid.
  used <- lapply(cap, function(v) numeric(horizon))
  consumed <- stats::setNames(lapply(materials, function(m) numeric(horizon)), materials)
  plan <- empty
  for (ch in choices[which(x[seq_len(n)] == 1)]) {
    .p_check(is.null(plan[[ch$id]]), "ERR_SOLUTION_CHECK")
    for (k in names(ch$budget_use)) spent[[k]] <- .p_limit(spent[[k]]+ch$budget_use[[k]])
    plan[[ch$id]] <- ch[c("mode","start","finish")]
    for (r in names(ch$loads)) {
      idx <- (ch$start+1L):ch$finish
      used[[r]][idx] <- .p_limit(used[[r]][idx]+ch$loads[[r]])
    }
    for (m in names(needs[[ch$id]])) {
      idx <- (ch$start+1L):horizon
      consumed[[m]][idx] <- .p_limit(consumed[[m]][idx] + needs[[ch$id]][[m]])
    }
  }
  .p_check(setequal(names(plan), names(tasks)), "ERR_SOLUTION_CHECK")
  .p_check(all(vapply(names(used), function(r) all(used[[r]] <= cap[[r]]), TRUE)), "ERR_SOLUTION_CHECK")
  .p_check(all(vapply(materials, function(m) {
    maximum <- if (is.null(stock[[m]])) numeric(horizon) else stock[[m]]
    all(consumed[[m]] <= maximum)
  }, TRUE)), "ERR_SOLUTION_CHECK")
  for (id in names(tasks)) for (p in preds[[id]]) {
    .p_check(plan[[id]]$start >= plan[[p]]$finish, "ERR_SOLUTION_CHECK")
  }
  finish <- max(vapply(plan[objective], "[[", 0, "finish"))
  .p_check(abs(finish - fit$objval) < 1e-6, "ERR_SOLUTION_CHECK")
  .p_check(all(unlist(spent) <= unlist(limits)),"ERR_SOLUTION_CHECK")
  c(list(schedule = plan, finish_day = finish, optimal = TRUE), budget_balance())
}

schedule_job_shop <- function(operations, capacities, setups=NULL, search=NULL, objective=NULL) {
  inp <- as.list(environment())
  .p_seed("schedule.job_shop", inp, function() {
    .p_check(is.null(setups)||is.list(setups))
    .p_check(is.null(search)||is.list(search),"ERR_SEARCH_LIMIT")
    if(!is.null(setups$time_limit_seconds)) {
      .p_check(is.null(search$time_limit_seconds),"ERR_SEARCH_LIMIT")
      search$time_limit_seconds <- setups$time_limit_seconds
    }
    if(!is.null(search) || !is.null(objective)) .shop_bounded(operations,capacities,setups,search,objective)
    else if(is.null(setups)) .c_calendar(operations,capacities)
    else .prod_shop(operations,capacities,setups)
  })
}

project_resource_schedule <- function(activities, capacities, budgets=NULL, material_demand=list(),
                                      opening=list(), receipts=list(), gates=NULL, known_at=NULL, skills=NULL, objective=NULL) {
  inp <- as.list(environment())
  .p_seed("project.resource_schedule", inp, function() {
    if (!is.null(gates)) {
      cleared <- .pr_cleared(activities,gates,known_at)
      if (!is.null(cleared$status)) return(cleared)
      activities <- unname(cleared$jobs)
    }
    if(!is.null(objective)||!is.null(skills)||any(vapply(activities,function(a)
      any(vapply(a$modes,function(m)any(c("cost","qualified","skill_requirements") %in% names(m)),FALSE)),FALSE)))
      return(.project_modes(activities,capacities,budgets,material_demand,opening,receipts,skills,objective))
    .c_calendar(activities,capacities,material_demand,opening,receipts,budgets=budgets)
  })
}

promise_ctp <- function(operations, capacities, material_demand, opening, receipts, gates,
                        completion_operations=NULL, alternatives=NULL, known_at=NULL, planning_day=NULL) {
  inp <- as.list(environment())
  .p_seed("promise.ctp",inp,function() do.call(.pr_ctp,inp))
}

promise_prerequisites <- function(requirements,evidence,as_of,known_at,execution_until=NULL,
                                  responsibilities=NULL,detail=FALSE) {
  inp <- as.list(environment())
  .p_seed("promise.prerequisites",inp,function() do.call(.pr_requirements,inp))
}

promise_compare_variants <- function(variants, priority = c("finish_day", "cost", "emissions"), plan_basis=NULL) {
  inp <- as.list(environment())
  .p_seed("promise.compare_variants", inp, function() {
    fields <- unname(vapply(priority, .p_id, ""))
    .p_check(length(fields) == 3 && setequal(fields, c("finish_day","cost","emissions")))
    extra <- list()
    if (!is.null(plan_basis)) {b <- .variant_bind(variants,plan_basis); variants <- b$rows; extra <- b$extra}
    data <- .p_named(variants)
    data <- data[.p_sort(names(data))]
    eligible <- vapply(data, function(r) all(vapply(c("qualified","equivalent","complete"), function(k) isTRUE(r[[k]]), TRUE)), TRUE)
    ok <- data[eligible]
    metrics <- lapply(ok, function(r) c(finish_day = .p_day(r$finish_day), cost = .p_dec(r$cost), emissions = .p_dec(r$emissions))[fields])
    front <- names(Filter(function(row) !any(vapply(metrics, function(other) all(other <= row) && any(other < row), TRUE)), metrics))
    best <- NULL
    for (k in front) if (is.null(best) || .p_score_wins(-metrics[[k]], -metrics[[best]])) best <- k
    if (!is.null(plan_basis)) extra$dominated <- as.list(setdiff(names(metrics),front))
    c(list(best = best, pareto = as.list(front), excluded = as.list(names(data)[!eligible])),extra)
  })
}

schedule_execution_bindings <- function(operations, as_of, known_at=NULL, revisions=list(), capacity=NULL) {
  inp <- as.list(environment())
  .p_seed("schedule.execution_bindings", inp, function() {
    if (!is.null(capacity)) {
      state <- schedule_execution_bindings(operations,as_of,known_at,revisions)
      if (state$status!="OK") return(c(list(status=state$status),state$value))
      jobs <- lapply(state$value$bindings,function(b) list(id=b$id,start=b$start,
          duration=b$finish-b$start,loads=stats::setNames(list(1),b$resource)))
      return(c(state$value,.c_check_intervals(capacity,jobs)))
    }
    if(!is.null(known_at)||length(revisions)||any(vapply(operations,function(r) any(c("kind","cancellation","frozen_start","arrival_day") %in% names(r)),FALSE)))
      return(.prod_execution(operations,as_of,known_at,revisions))
    at <- .p_day(as_of)
    rows <- .p_named(operations)
    remaining <- consumed <- stats::setNames(list(), character())
    bindings <- list()
    for (id in .p_sort(names(rows))) {
      row <- rows[[id]]
      total <- .p_day(row$planned_work)
      done <- .p_day(row$completed_work)
      .p_check(done <= total && is.logical(row$preemptible) && length(row$preemptible) == 1L && !is.na(row$preemptible))
      quantities <- .p_map(row$consumed_material, .p_dec)
      started <- !is.null(row$actual_start)
      if (started) .p_check(.p_day(row$actual_start) <= at) else .p_check(done == 0 && !any(unlist(quantities) != 0))
      for (m in names(quantities)) consumed[[m]] <- .p_limit(.c_get(consumed,m)+quantities[[m]])
      remaining[[id]] <- total-done
      if (started && total > done && !row$preemptible) bindings[[length(bindings)+1L]] <-
        list(id = id, resource = .p_id(row$resource), start = at, finish = as.double(at)+total-done)
    }
    list(bindings = bindings, remaining_work = remaining, consumed_material = lapply(consumed, .p_txt))
  })
}

schedule_dispatch <- function(jobs, available_days, rule = "edd", state=NULL) {
  inp <- as.list(environment())
  .p_seed("schedule.dispatch", inp, function() {
    if(!is.null(state)) return(.prod_dispatch(jobs,available_days,rule,state))
    .p_check(rule %in% c("fifo","edd","spt","critical_ratio"))
    days <- sort(unique(vapply(available_days, .p_day, 0L)))
    pending <- lapply(.p_named(jobs), function(j) {
      duration <- .p_day(j$duration)
      .p_check(duration > 0)
      list(ready = .p_day(j$ready_day), due = .p_day(j$due_day), duration = duration)
    })
    pending <- pending[.p_sort(names(pending))]
    free <- 0
    schedule <- list()
    for (d in days[days >= free]) {
      if (d < free) next
      candidates <- Filter(function(j) j$ready <= d && j$duration <= length(days) &&
                             all(seq.int(d,length.out=j$duration) %in% days), pending)
      if (!length(candidates)) next
      score <- vapply(candidates, function(j) switch(rule, fifo = j$ready, edd = j$due, spt = j$duration,
                                                       critical_ratio = (j$due-d)/j$duration), 0)
      tied <- names(score)[score == min(score)]
      id <- tied[1L]
      free <- d + pending[[id]]$duration
      pending[[id]] <- NULL
      schedule[[length(schedule)+1L]] <- list(id = id, start = d, finish = free, tied = as.list(tied))
    }
    list(schedule = schedule, unscheduled = as.list(names(pending)), complete = !length(pending))
  })
}

project_kit_ready <- function(requirements, opening, receipts, prerequisites, site_windows, horizon_day, kits=NULL, substitutions=list(), allocations=list(), zero_policy=NULL, detail=FALSE) {
  inp <- as.list(environment())
  .p_seed("project.kit_ready", inp, function() {
    .p_check(is.null(zero_policy) || (length(zero_policy)==1L && zero_policy %in% c("ignore","reject")),"ERR_KIT_REQUIREMENTS")
    .p_check(.ec_bool(detail),"ERR_KIT_REQUIREMENTS")
    policy <- if(!is.null(zero_policy)) zero_policy else if(!is.null(kits)) "ignore" else "reject"
    if(!is.null(kits)) return(.project_kits(requirements,opening,receipts,prerequisites,site_windows,horizon_day,kits,substitutions,allocations,policy))
    .p_check(!length(substitutions) && !length(allocations),"ERR_KIT_PORTFOLIO_REQUIRED")
    need <- .p_map(requirements, .p_dec)
    if(policy=="ignore") need <- Filter(function(q)q>0,need)
    .p_check(length(need) && all(unlist(need) > 0))
    missing <- vapply(prerequisites,is.null,TRUE)
    if(any(missing)) return(c(list(status="UNDETERMINED",code="ERR_UNKNOWN_GATE"),
                              if(detail) list(unknown_gates=as.list(.p_sort(names(prerequisites)[missing])))))
    ready <- max(c(0, vapply(prerequisites, .p_day, 0L)))
    windows <- lapply(site_windows, function(w) {
      ends <- c(.p_day(w$start), .p_day(w$end))
      .p_check(ends[1] < ends[2])
      ends
    })
    events <- lapply(.p_named(receipts), function(r) list(material = .p_id(r$material), day = .p_day(r$day), qty = .p_dec(r$qty)))
    events <- split(events, vapply(events, "[[", 0L, "day"))
    stock <- .p_map(opening, .p_dec)
    first <- NULL
    series <- lapply(0:.p_day(horizon_day), function(t) {
      for (e in events[[as.character(t)]]) stock[[e$material]] <<- .p_limit(.c_get(stock, e$material)+e$qty)
      kits <- min(vapply(names(need), function(m) .c_get(stock,m) %/% need[[m]], 0))
      usable <- if (t >= ready && any(vapply(windows, function(w) w[1] <= t && t < w[2], TRUE))) kits else 0
      if (usable > 0 && is.null(first)) first <<- t
      value <- list(day = t, material_kits = kits, ready_kits = usable)
      if(detail) {
        mats <- .p_sort(union(names(stock),names(need)))
        limit <- names(Filter(function(m).c_get(stock,m)<(kits+1)*need[[m]],stats::setNames(as.list(names(need)),names(need))))
        value$limiting_materials <- as.list(.p_sort(limit))
        value$remaining_after_material_kits <- stats::setNames(lapply(mats,function(m)
          .p_txt(.c_get(stock,m)-kits*.c_get(need,m))),mats)
        value$pending_gates <- as.list(.p_sort(names(Filter(function(d)d>t,prerequisites))))
        value$site_open <- any(vapply(windows,function(w)w[1]<=t && t<w[2],FALSE))
      }
      value
    })
    list(series = series, earliest_ready = first)
  })
}

project_change_milestones <- function(jobs, changed_durations, milestones, calendar=NULL) {
  inp <- as.list(environment())
  .p_seed("project.change_milestones", inp, function() {
    tasks <- .p_named(jobs)
    .p_check(all(names(changed_durations) %in% names(tasks)))
    revised <- tasks
    for (id in names(changed_durations)) revised[[id]]$duration <- .p_day(changed_durations[[id]])
    if (!is.null(calendar)) return(.miles_evaluate(tasks,revised,milestones,calendar))
    starts <- function(rr) {
      x <- project_critical_path(unname(rr))
      .p_check(x$status == "OK", x$value$code)
      vapply(names(rr), function(id) x$value$earliest_start[[id]] + rr[[id]]$duration, 0)
    }
    old <- starts(tasks)
    nextday <- starts(revised)
    rows <- .p_named(milestones)
    out <- lapply(.p_sort(names(rows)), function(id) {
      row <- rows[[id]]
      ops <- vapply(row$requires, .p_id, "")
      .p_check(length(ops) > 0L && all(ops %in% names(tasks)))
      before <- max(old[ops])
      after <- max(nextday[ops])
      actual <- .miles_achieved(row)
      if(!is.null(actual)) before <- after <- actual
      list(id = id, original_day = before, revised_day = after, change_days = after-before,
           payment_day = after+.p_day(row$payment_lag), amount = .p_txt(.p_dec(row$amount)))
    })
    list(milestones = out)
  })
}

schedule_aggregate_plan <- function(demand, capacities, unit_costs, holding_cost, backlog_cost,
                                    initial_inventory = "0", initial_backlog = "0",
                                    terminal_inventory = "0", terminal_backlog = "0", basis=NULL, staffing=NULL) {
  inp <- as.list(environment())
  .p_seed("schedule.aggregate_plan", inp, function() {
    gross <- .d_series(demand)
    n <- length(gross)
    if(!is.null(basis)) {
      normalized <- .prod_basis(capacities,basis,n)
      .p_check(setequal(names(capacities),names(unit_costs)))
      if(length(normalized$unknown)) return(list(status="UNDETERMINED",code="ERR_UNKNOWN_CHANNEL",
                                            unknown_channels=as.list(normalized$unknown)))
      capacities <- normalized$cap
    }
    channels <- .p_sort(names(capacities))
    .p_check(n > 0L && length(channels) && setequal(channels, names(unit_costs)))
    expand <- function(x) .c_vec(x,n,TRUE,.scm_nonnegative)
    cap <- lapply(capacities[channels],expand)
    costs <- lapply(unit_costs[channels], expand)
    holding <- expand(holding_cost)
    backlog <- expand(backlog_cost)
    initial <- .scm_nonnegative(initial_inventory)
    prevback <- .scm_nonnegative(initial_backlog)
    final <- .scm_nonnegative(terminal_inventory)
    lastback <- .scm_nonnegative(terminal_backlog)
    .p_check(!(initial > 0 && prevback > 0) && !(final > 0 && lastback > 0))
    m <- length(channels)
    index <- matrix(seq_len((m+2L)*n), nrow=n)
    rhs <- gross
    rhs[1L] <- gross[1L]-initial+prevback
    eq <- matrix(0, n, length(index))
    for (t in seq_len(n)) {
      eq[t,index[t,seq_len(m)]] <- 1
      eq[t,index[t,m+1L]] <- -1
      eq[t,index[t,m+2L]] <- 1
      if (t > 1L) eq[t,index[t-1L,c(m+1L,m+2L)]] <- c(1,-1)
    }
    bounds <- diag(length(index))[c(index[,seq_len(m)], index[n,c(m+1L,m+2L)]),,drop=FALSE]
    cost <- c(unlist(costs, use.names=FALSE), holding, backlog)
    allrhs <- c(rhs,unlist(cap,use.names=FALSE),final,lastback)
    dirs <- c(rep("=",n),rep("<=",m*n),"=","=")
    constraints <- rbind(eq,bounds)
    personnel <- list()
    integers <- integer()
    if (!is.null(staffing)) {
      channel <- match(.p_id(staffing$channel),channels)
      initial_staff <- .p_day(staffing$initial)
      lead <- min(n,.p_day(.mb_value(staffing$hire_lead,0)))
      lower <- .c_vec(staffing$minimum,n,TRUE,.p_day)
      upper <- .c_vec(staffing$maximum,n,TRUE,.p_day)
      .p_check(!is.na(channel) && all(lower<=upper))
      rates <- expand(staffing$units_per_worker)
      integers <- length(cost)+seq_len(3L*n)
      staff <- matrix(integers,nrow=n)
      hire_charge <- c(numeric(lead),expand(staffing$hire_cost)[seq_len(n-lead)])
      cost <- c(cost,expand(staffing$wage),hire_charge,expand(staffing$release_cost))
      constraints <- cbind(constraints,matrix(0,nrow(constraints),3L*n))
      limits <- matrix(0,4L*n,length(cost))
      for (t in seq_len(n)) {
        limits[t,staff[t,]] <- c(1,-1,1)
        if (t>1L) limits[t,staff[t-1L,1L]] <- -1
        limits[n+t,index[t,channel]] <- 1
        limits[n+t,staff[t,1L]] <- -rates[t]
        limits[2L*n+t,staff[t,1L]] <- 1
        limits[3L*n+t,staff[t,1L]] <- 1
      }
      constraints <- rbind(constraints,limits)
      dirs <- c(dirs,rep("=",n),rep("<=",2L*n),rep(">=",n))
      allrhs <- c(allrhs,initial_staff,numeric(2L*n-1L),upper,lower)
      if (lead>0) {
        lock <- numeric(length(cost))
        lock[staff[seq_len(lead),2L]] <- 1
        constraints <- rbind(constraints,lock)
        dirs <- c(dirs,"=")
        allrhs <- c(allrhs,0)
      }
    }
    fit <- if (length(integers)) lpSolve::lp("min",cost,constraints,dirs,allrhs,int.vec=integers)
           else lpSolve::lp("min",cost,constraints,dirs,allrhs)
    if (fit$status == 2L) return(list(status = "INFEASIBLE", code = "ERR_AGGREGATE_PLAN"))
    if (fit$status != 0L) return(list(status = "NOT_SOLVED", code = "ERR_AGGREGATE_SOLVER"))
    x <- fit$solution
    if (length(integers)) {
      levels <- round(x[staff[,1L]])
      changes <- diff(c(initial_staff,levels))
      hires <- pmax(0,changes)
      releases <- pmax(0,-changes)
      x[integers] <- c(levels,hires,releases)
      .p_check(!any(hires[seq_len(lead)]>0) && all(levels>=lower & levels<=upper) &&
               all(x[index[,channel]]<=levels*rates+1e-7),"ERR_SOLUTION_CHECK")
      personnel <- list(workforce=as.list(levels),hires=as.list(hires),releases=as.list(releases),
                        labor_cost=sum(cost[integers]*x[integers]))
      if (lead>0) personnel$hire_orders <- as.list(c(hires[-seq_len(lead)],numeric(lead)))
    }
    .p_check(all(abs(eq %*% x[seq_along(index)] - rhs) <= 1e-7) && all(x >= -1e-7), "ERR_SOLUTION_CHECK")
    runs <- stats::setNames(lapply(seq_len(m), function(j) {
      q <- x[index[,j]]
      .p_check(all(q <= cap[[j]]+1e-7),"ERR_SOLUTION_CHECK")
      as.list(q)
    }),channels)
    inv <- x[index[,m+1L]]
    debt <- x[index[,m+2L]]
    .p_check(abs(utils::tail(inv,1)-final) < 1e-7 && abs(utils::tail(debt,1)-lastback) < 1e-7 &&
               abs(sum(cost*x)-fit$objval) < 1e-7*(1+abs(fit$objval)), "ERR_SOLUTION_CHECK")
    overlap <- pmin(inv,debt)
    detail <- list()
    if(!is.null(basis)) detail <- list(output_unit=basis$output_unit,
        qualified_capacity=lapply(cap,function(v) lapply(v,.scm_text)),
        capacity_used=stats::setNames(lapply(channels,function(k)
          as.list(unlist(runs[[k]],use.names=FALSE)/expand(basis$channels[[k]]$units_per_capacity))),channels))
    c(detail,personnel,list(production = runs, inventory = as.list(inv-overlap), backlog = as.list(debt-overlap), total_cost = fit$objval))
  }, limits = "Aggregate period capacity does not certify a feasible operation sequence.")
}

allocation_ration <- function(available, claims, protected = NULL, policy = "proportional",
                              minimum_lots = NULL, carryover_rules = NULL) {
  inp <- as.list(environment())
  .p_seed("allocation.ration", inp, function() {
    n <- .p_day(available)
    ids <- .p_sort(names(claims))
    cap <- vapply(claims[ids], .p_day, 0L)
    .p_check(all(names(protected) %in% ids) && policy %in% c("proportional","max_min","lexicographic_service"))
    out <- cap*0
    out[names(protected)] <- vapply(protected, .p_day, 0L)
    .p_check(all(out <= cap))
    if (sum(out) > n) return(list(status = "INFEASIBLE", code = "ERR_PROTECTED_SHORTFALL"))
    original <- cap
    .p_check(all(names(minimum_lots) %in% ids) && all(names(carryover_rules) %in% ids))
    floors <- cap*0+1
    floors[names(minimum_lots)] <- vapply(minimum_lots,.p_day,0L)
    .p_check(all(floors>0))
    limits <- cap*0
    limits[names(carryover_rules)] <- vapply(carryover_rules,.p_day,0L)
    base <- out
    base[out>0] <- pmax(out[out>0],floors[out>0])
    if (sum(base)>n || any(base>cap))
      return(list(status="INFEASIBLE",code="ERR_PROTECTED_SHORTFALL"))
    impossible <- base==0 & floors>pmin(cap,n-sum(base))
    excluded <- as.list(ids[impossible])
    cap[impossible] <- 0
    repeat {
      out <- base
      need <- cap-out
      free <- min(sum(need), n-sum(out))
      if (free > 0 && policy == "proportional") {
        numer <- .p_limit(need*free)
        denom <- sum(need)
        units <- numer %/% denom
        extra <- free-sum(units)
        tie <- order(-(numer %% denom), ids, method = "radix")[seq_len(extra)]
        units[tie] <- units[tie]+1
        out <- out+units
      } else if (free > 0 && policy == "max_min") {
        low <- 0
        high <- max(cap)
        while (low < high) {
          mid <- floor((low+high+1)/2)
          if (sum(pmax(0,pmin(cap,mid)-out)) <= free) low <- mid else high <- mid-1
        }
        give <- pmax(0,pmin(cap,low)-out)
        out <- out+give
        rem <- free-sum(give)
        more <- which(out == low & out < cap)[seq_len(rem)]
        out[more] <- out[more]+1
      } else for (id in ids) {
        give <- min(need[id],free)
        out[id] <- out[id]+give
        free <- free-give
      }
      small <- rev(which(out>0 & out<floors))
      if (!length(small)) break
      rejected <- small[which.min(out[small])]
      excluded[[length(excluded)+1L]] <- ids[rejected]
      cap[rejected] <- 0
    }
    unmet <- original-out
    result <- list(allocated=as.list(out),unmet=as.list(unmet),unallocated=n-sum(out))
    if (!is.null(minimum_lots) || !is.null(carryover_rules)) {
      result$excluded_lots <- excluded
      result$protected_floor <- as.list(base)
      result$carryover <- as.list(pmin(unmet,limits))
    }
    result
  })
}

allocation_capacity_value <- function(supply, orders, changes, node_limit=NULL) {
  inp <- as.list(environment())
  .p_seed("allocation.capacity_value", inp, function() {
    bounds <- function(res) {
      value <- res$value
      margin <- .p_dec(value$margin,FALSE)
      if (res$status=="OK") return(c(margin,margin))
      if (all(unlist(value$fulfilled_orders_by_tier)==unlist(value$upper_bound$counts)))
        return(c(margin,.p_dec(value$upper_bound$margin,FALSE)))
      margins <- vapply(orders,function(row) .p_dec(row$margin,FALSE),0)
      c(sum(pmin(0,margins)),sum(pmax(0,margins)))
    }
    base <- allocation_optimize(supply,orders,node_limit=node_limit)
    if (!base$status %in% c("OK","FEASIBLE")) return(c(list(status=base$status),base$value))
    rows <- .p_named(changes)
    cases <- list()
    provisional <- base$status!="OK"
    for (id in .p_sort(names(rows))) {
      change <- rows[[id]]
      cap <- .p_map(supply,.p_dec)
      for (k in names(change$additional_capacity)) cap[[k]] <- .p_limit(.c_get(cap,k)+.p_dec(change$additional_capacity[[k]]))
      sol <- allocation_optimize(lapply(cap,.p_txt), orders,node_limit=node_limit)
      if (!sol$status %in% c("OK","FEASIBLE")) return(c(list(status=sol$status,change_id=id),sol$value))
      diff <- .p_limit(.p_dec(sol$value$margin,FALSE)-.p_dec(base$value$margin,FALSE))
      counts <- sol$value$fulfilled_orders_by_tier
      for (k in names(counts)) counts[[k]] <- counts[[k]]-base$value$fulfilled_orders_by_tier[[k]]
      breakdown <- list()
      if ("cost_breakdown" %in% names(change)) {
        parts <- change$cost_breakdown
        categories <- c("avoidable","opportunity","sunk")
        .p_check(length(parts)==3L && setequal(names(parts),categories))
        values <- lapply(parts[categories],.p_dec)
        cost <- .p_limit(values$avoidable + values$opportunity)
        if ("cost" %in% names(change))
          .p_check(.p_dec(change$cost)==cost,"ERR_COST_RECONCILIATION")
        breakdown <- list(cost_breakdown=lapply(values,.p_txt),incremental_cost=.p_txt(cost))
      } else cost <- .p_dec(change$cost)
      if (base$status!="OK" || sol$status!="OK") {
        provisional <- TRUE
        b <- bounds(base)
        v <- bounds(sol)
        low <- v[1L]-b[2L]-cost
        high <- v[2L]-b[1L]-cost
        sign <- if (low>0) "POSITIVE" else if (high<0) "NEGATIVE" else
          if (low==0 && high==0) "ZERO" else "UNDETERMINED"
        cases[[length(cases)+1L]] <- c(list(id=id,status="UNDETERMINED",net_margin_sign=sign,
          net_margin_lower=.p_txt(low),net_margin_upper=.p_txt(high),
          trial=sol$value),breakdown)
        next
      }
      cases[[length(cases)+1L]] <- c(list(id = id, selected = sol$value$selected, margin_change = .p_txt(diff),
           net_margin_change = .p_txt(diff-cost), tier_count_change = counts),breakdown)
    }
    list(status=if (provisional) "UNDETERMINED" else "OK",baseline = base$value, changes = cases)
  })
}

allocation_repromise <- function(supply, orders, originally_promised, frozen,horizon_day=NULL,receipts=NULL,
                                 commitments=NULL,protected=NULL,freeze_through=NULL,delivery_evidence=NULL) {
  inp <- as.list(environment())
  .p_seed("allocation.repromise", inp, function() {
    rows <- .p_named(orders)
    if (!is.null(horizon_day)) {
      original <- .p_map(originally_promised,.p_day)
      no_proposal <- function(out) {
        if(!is.null(delivery_evidence)) out$otif <- .a_otif(original,NULL,delivery_evidence)
        out
      }
      fixed <- vapply(frozen,.p_id,"")
      .p_check(!anyDuplicated(fixed) && all(fixed %in% names(original)) && all(names(original) %in% names(rows)))
      if (!is.null(freeze_through)) fixed <- union(fixed,names(original)[unlist(original)<=.p_day(freeze_through)])
      for (k in fixed) {
        t <- original[[k]]
        r <- rows[[k]]
        if (t>(if(is.null(r$latest_day)) horizon_day else r$latest_day) ||
            (!is.null(r$earliest_day) && t<r$earliest_day) || (!is.null(r$fixed_day) && r$fixed_day!=t))
          return(no_proposal(list(status="INFEASIBLE",code="ERR_FROZEN_PROMISE_DATE")))
        r$mandatory <- TRUE
        r$fixed_day <- t
        rows[[k]] <- r
      }
      out <- .pr_dated_portfolio(supply,rows,horizon_day,receipts,commitments,protected,FALSE,original)
      if (is.null(out$deliveries)) return(no_proposal(out))
      journal <- list()
      for(k in .p_sort(union(names(original),names(out$deliveries)))) {
        was <- original[[k]]
        now <- out$deliveries[[k]]$day
        if (!identical(was,now))
          journal[[length(journal)+1L]] <- list(id=k,previous_day=was,proposed_day=now,
               action=if(is.null(was)) "award" else if(is.null(now)) "withdraw" else "reschedule")
      }
      out$original <- original
      out$changes <- journal
      if(!is.null(delivery_evidence)) out$otif <- .a_otif(original,lapply(out$deliveries,"[[","day"),delivery_evidence)
      return(out)
    }
    .p_check(is.null(receipts) && is.null(commitments) && is.null(protected) && is.null(freeze_through) && is.null(delivery_evidence),"ERR_ALLOCATION_PROFILE")
    original <- vapply(originally_promised, .p_id, "")
    fixed <- vapply(frozen, .p_id, "")
    .p_check(!anyDuplicated(original) && !anyDuplicated(fixed) && all(fixed %in% original) &&
               all(original %in% names(rows)))
    tiers <- sort(unique(vapply(rows, function(r) .p_day(r$tier), 0L)))
    rows <- lapply(rows, function(r) {
      r$tier <- match(r$tier, tiers)-1L + (if (!r$id %in% original) length(tiers) else 0L)
      .p_check(is.logical(r$mandatory) && length(r$mandatory) == 1L && !is.na(r$mandatory))
      r$mandatory <- r$mandatory || r$id %in% fixed
      r
    })
    sol <- allocation_optimize(supply, unname(rows))
    if (sol$status != "OK") return(list(status = if (identical(sol$value$code,"ERR_HARD_COMMITMENTS_INFEASIBLE")) "INFEASIBLE" else sol$status, code = sol$value$code))
    selected <- unlist(sol$value$selected, use.names=FALSE)
    changed <- .p_sort(c(setdiff(original,selected), setdiff(selected,original)))
    list(original = as.list(.p_sort(original)), selected = sol$value$selected, changes = lapply(changed,function(id)
           list(id=id, action=if (id %in% original) "withdraw" else "award")), margin = sol$value$margin)
  })
}

.c_check_intervals <- function(capacity,jobs,resource_skills=NULL) {
  skill_map <- function(x) {
    .p_check(is.null(x) || is.list(x))
    .p_map(x,function(values) {
      .p_check(is.list(values) || is.character(values))
      vapply(values,.p_id,"")
    })
  }
  available_skills <- skill_map(resource_skills)
  resources <- .p_map(capacity,function(c) {
    if (!is.list(c)) return(list(fixed=.p_dec(c),calendar=NULL))
    windows <- lapply(c,function(w) c(start=.p_dec(w$start),finish=.p_dec(w$finish),cap=.p_dec(w$capacity)))
    if (!length(windows)) return(list(fixed=0,calendar=NULL))
    windows <- do.call(rbind,windows)
    windows <- windows[order(windows[,"start"]),,drop=FALSE]
    .p_check(all(windows[,"start"]<windows[,"finish"]))
    if(nrow(windows)>1L) .p_check(all(windows[-1L,"start"]>=windows[-nrow(windows),"finish"]))
    list(fixed=0,calendar=windows)
  })
  rows <- .p_named(jobs)
  ids <- .p_sort(names(rows))
  active <- events <- list()
  problems <- segments <- list()
  for (id in ids) {
    job <- rows[[id]]
    a <- .p_dec(job$start)
    b <- .p_limit(a+.p_dec(job$duration))
    if (!is.null(job$fixed_start) && .p_dec(job$fixed_start)!=a)
      problems[[length(problems)+1L]] <- list(kind="fixed_start",job=id)
    active[[id]] <- c(start=a,finish=b)
    loads <- .p_map(job$loads,.p_dec)
    .p_check(all(names(loads) %in% names(resources)))
    needs <- skill_map(job$required_skills)
    for (resource in .p_sort(names(needs))) {
      .p_check(resource %in% names(loads) && loads[[resource]]>0)
      required <- needs[[resource]]
      available <- available_skills[[resource]]
      missing <- .p_sort(setdiff(required,available))
      if (length(missing)) problems[[length(problems)+1L]] <- list(kind="skill",job=id,
          resource=resource,missing=as.list(missing))
    }
    for (r in names(loads)) events[[r]] <- rbind(events[[r]],c(a,loads[[r]]),c(b,-loads[[r]]))
  }
  for (id in ids) for (other in .p_sort(vapply(rows[[id]]$predecessors,.p_id,""))) {
    .p_check(other %in% ids)
    if (active[[other]][2L]>active[[id]][1L])
      problems[[length(problems)+1L]] <- list(kind="precedence",job=id,predecessor=other)
  }
  for (id in .p_sort(names(events))) {
    e <- events[[id]]
    windows <- resources[[id]]$calendar
    bounds <- unique(e[,1L])
    if (!is.null(windows)) {
      boundaries <- as.vector(windows[,c("start","finish"),drop=FALSE])
      bounds <- unique(c(bounds,boundaries[boundaries>min(bounds) & boundaries<max(bounds)]))
    }
    bounds <- sort(bounds)
    if (length(bounds)<2L) next
    sums <- rowsum(matrix(e[,2L],ncol=1L),match(e[,1L],bounds),reorder=FALSE)
    deltas <- numeric(length(bounds))
    deltas[as.integer(rownames(sums))] <- sums[,1L]
    load <- .p_limit(cumsum(deltas))
    for (i in seq_len(length(bounds)-1L)) {
      a <- bounds[i]
      b <- bounds[i+1L]
      ceiling <- resources[[id]]$fixed
      if (!is.null(windows)) {
        j <- findInterval(a,windows[,"start"])
        if (j>0L && a<windows[j,"finish"]) ceiling <- windows[j,"cap"]
      }
      segment <- list(resource=id,start=.p_txt(a),finish=.p_txt(b))
      segments[[length(segments)+1L]] <- c(segment,list(load=.p_txt(load[i]),capacity=.p_txt(ceiling)))
      if (load[i]>ceiling) problems[[length(problems)+1L]] <- c(list(kind="capacity"),segment)
    }
  }
  list(status=if(length(problems)) "VIOLATION" else "OK",
       code=if(length(problems)) "SCHEDULE_VIOLATION" else "CAPACITY_FEASIBLE",
       segments=segments,violations=problems)
}
