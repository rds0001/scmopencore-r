# Finite processing-slot search with a separately reconstructed machine setup calendar.
.shop_bounded <- function(operations,capacities,setups,search,objective=NULL) {
  ranked <- !is.null(objective)
  if (!ranked || !is.null(search)) .p_check(is.list(search) && length(search)>0 && !is.null(names(search)) && !anyDuplicated(names(search)) && all(names(search) %in% c("node_limit","time_limit_seconds")),"ERR_SEARCH_LIMIT")
  budget <- if("node_limit" %in% names(search)) .p_day(search$node_limit) else Inf
  seconds <- if("time_limit_seconds" %in% names(search)) .scm_nonnegative(search$time_limit_seconds) else Inf
  .p_check(seconds>0,"ERR_SEARCH_LIMIT")
  tasks <- .p_named(operations)
  cap <- .p_map(capacities,.c_vec)
  h <- unique(lengths(cap))
  .p_check(length(h)<=1L && (length(h)>0||!length(tasks)))
  horizon <- if(length(h)) unname(h[1L]) else 0L
  machines <- list()
  if(!is.null(setups)) {
    .p_check(is.list(setups) && all(names(setups) %in% c("machines","time_limit_seconds")))
    machines <- setups$machines
    .p_check(length(machines)>0 && all(names(machines) %in% names(cap)))
  }
  for(m in names(machines)) {
    cfg <- machines[[m]]
    .p_id(cfg$initial_family)
    .p_check(all(cap[[m]] %in% c(0,1e6)))
    for(old in names(cfg$transitions)) for(f in names(cfg$transitions[[old]])) {
      .p_id(old);.p_id(f)
      .p_check(.p_day(cfg$transitions[[old]][[f]])==0 || old!=f)
    }
  }
  preds <- ready <- latest <- fixed <- modes <- family <- list()
  for(k in names(tasks)) {
    r <- tasks[[k]]
    preds[[k]] <- unname(vapply(r$predecessors,.p_id,""))
    .p_check(!anyDuplicated(preds[[k]]) && all(preds[[k]] %in% names(tasks)))
    ready[[k]] <- .p_day(r$ready_day)
    latest[[k]] <- if(is.null(r$latest_finish)) horizon else min(horizon,.p_day(r$latest_finish))
    if(!is.null(r$fixed_start)) fixed[[k]] <- .p_day(r$fixed_start)
    if(length(machines)) family[[k]] <- .p_id(r$family)
    opts <- .p_named(r$modes)
    .p_check(is.null(r$fixed_mode) || r$fixed_mode %in% names(opts))
    modes[[k]] <- list()
    for(a in .p_sort(names(opts))) {
      v <- opts[[a]]
      dur <- .p_day(v$duration)
      loads <- .p_map(v$loads,.p_dec)
      .p_check(dur>0 && all(names(loads) %in% names(cap)))
      m <- NULL;prep <- list()
      if(length(machines)) {
        m <- .p_id(v$machine); prep <- .p_map(v$setup_loads,.p_dec)
        .p_check(m %in% names(machines) && all(names(prep) %in% names(cap)) &&
          .c_get(loads,m)==1e6 && (is.null(prep[[m]])||prep[[m]]==1e6))
        .p_check(all(vapply(setdiff(names(machines),m),function(o) .c_get(loads,o)==0 && .c_get(prep,o)==0,TRUE)))
        prep[[m]] <- 1e6
      } else .p_check(!length(v$budget_use),"ERR_UNKNOWN_BUDGET")
      if(is.null(r$fixed_mode) || r$fixed_mode==a) modes[[k]][[a]] <- list(dur=dur,loads=loads,m=m,prep=prep)
    }
  }
  order <- .p_topology(preds,"ERR_PROJECT_CYCLE")
  blank <- function() stats::setNames(list(),character())
  zero <- function() lapply(cap,function(v) numeric(length(v)))
  reconstruct <- function(plan) {
    for(m in names(machines)) {
      cfg <- machines[[m]]; before <- cfg$initial_family;free <- 0L
      selected <- order[vapply(order,function(k) identical(modes[[k]][[plan[[k]]$mode]]$m,m),TRUE)]
      begin <- vapply(plan[selected],"[[",0.0,"start")
      for(k in selected[base::order(begin,selected,method="radix")]) {
        r <- plan[[k]]; f <- family[[k]]
        prep <- if(before==f) 0L else cfg$transitions[[before]][[f]]
        if(is.null(prep) || r$start-prep<free) return(NULL)
        r$machine <- m;r$family <- f;r$setup_start <- r$start-prep;r$setup_duration <- prep
        plan[[k]] <- r;before <- f;free <- r$finish
      }
    }
    used <- zero();intervals <- list()
    for(k in order) {
      r <- plan[[k]];mode <- modes[[k]][[r$mode]]
      start <- r$start;end <- r$finish
      begin <- if(is.null(r$setup_start)) start else r$setup_start
      if(begin<ready[[k]] || end>latest[[k]] || end-start!=mode$dur ||
         (!is.null(fixed[[k]]) && fixed[[k]]!=start) ||
         any(vapply(plan[preds[[k]]],function(p) p$finish>begin,FALSE))) return(NULL)
      for(segment in list(list(a=begin,b=start,loads=mode$prep),list(a=start,b=end,loads=mode$loads))) {
        if(segment$b==segment$a) next
        slots <- seq.int(segment$a+1L,segment$b)
        for(res in names(segment$loads)) {
          used[[res]][slots] <- used[[res]][slots]+segment$loads[[res]]
          if(any(used[[res]][slots]>cap[[res]][slots])) return(NULL)
        }
        intervals[[length(intervals)+1L]] <- list(id=as.character(length(intervals)),start=segment$a,
          duration=segment$b-segment$a,loads=lapply(segment$loads,.p_txt))
      }
    }
    list(schedule=plan,intervals=intervals)
  }
  earliest <- list();impossible <- FALSE
  for(k in order) {
    if(!length(modes[[k]])) {impossible <- TRUE;break}
    start <- max(ready[[k]],fixed[[k]],unlist(earliest[preds[[k]]]))
    earliest[[k]] <- as.double(start)+min(vapply(modes[[k]],"[[",0.0,"dur"))
    if(earliest[[k]]>latest[[k]]) impossible <- TRUE
  }
  bound <- max(0,unlist(earliest))
  priority <- unname(vapply(objective,.p_id,""))
  if (ranked) {
    .p_check(length(priority)>0 && !anyDuplicated(priority) &&
             all(priority %in% c("makespan","tardiness","cost")),"ERR_OBJECTIVE")
    .p_check(!"tardiness" %in% priority || all(vapply(tasks,function(r) !is.null(r$due_day),FALSE)),"ERR_DUE_DAY")
    prices <- lapply(tasks,function(r) lapply(.p_named(r$modes),function(m) .p_dec(.mb_value(m$cost,0))))
  }
  score_plan <- function(plan,finish) {
    if (!ranked) return(finish)
    cost <- late <- 0
    for (id in names(plan)) {
      cost <- .p_limit(cost+prices[[id]][[plan[[id]]$mode]])
      if (!is.null(tasks[[id]]$due_day)) late <- late+max(0,plan[[id]]$finish-.p_day(tasks[[id]]$due_day))
    }
    c(makespan=finish*1e6,tardiness=late*1e6,cost=cost)[priority]
  }
  best_score <- NULL
  examined <- 0;best <- NULL;best_end <- Inf;stop <- NULL
  deadline <- proc.time()[["elapsed"]]+seconds
  expired <- function() {
    if(proc.time()[["elapsed"]]>=deadline) stop <<- "TIME_LIMIT"
    !is.null(stop)
  }
  visit <- function(i,finish,plan,used) {
    if(expired() || (!ranked && best_end==bound)) return()
    if(examined>=budget) {stop <<- "NODE_LIMIT";return()}
    examined <<- examined+1
    if(i>length(order)) {
      replay <- reconstruct(plan)
      if (!is.null(replay)) {
        score <- score_plan(replay$schedule,finish)
        if (is.null(best_score) || .p_score_wins(-score,-best_score)) {
          best <<- replay$schedule
          best_end <<- finish
          best_score <<- score
        }
      }
      return()
    }
    k <- order[i]
    lower <- max(ready[[k]],vapply(plan[preds[[k]]],"[[",0.0,"finish"))
    for(a in names(modes[[k]])) {
      mode <- modes[[k]][[a]]
      last <- latest[[k]]-mode$dur
      starts <- if(!is.null(fixed[[k]])) fixed[[k]] else if(lower<=last) seq.int(lower,last) else integer()
      for(start in starts) {
        if(expired() || (!ranked && best_end==bound)) return()
        end <- start+as.double(mode$dur)
        if(start<lower || end>latest[[k]] || (!ranked && max(end,finish)>=best_end)) next
        slots <- seq.int(start+1L,end)
        fits <- all(vapply(names(mode$loads),function(res)
          all(used[[res]][slots]+mode$loads[[res]]<=cap[[res]][slots]),TRUE))
        if(!fits) next
        child <- used
        for(res in names(mode$loads)) child[[res]][slots] <- child[[res]][slots]+mode$loads[[res]]
        plan[[k]] <- list(mode=a,start=start,finish=end)
        visit(i+1L,max(finish,end),plan,child)
      }
    }
  }
  if(!length(tasks)) {best <- blank();best_end <- 0} else if(!impossible) visit(1L,0,blank(),zero())
  if(!is.null(best)) {
    replay <- reconstruct(best)
    .p_check(!is.null(replay) && identical(replay$schedule,best),"ERR_SOLUTION_CHECK")
    windows <- lapply(cap,function(arr) lapply(seq_along(arr),function(i)
      list(start=i-1L,finish=i,capacity=.p_txt(arr[i]))))
    if(length(replay$intervals))
      .p_check(schedule_capacity_check(windows,replay$intervals)$status=="OK","ERR_SOLUTION_CHECK")
    .p_check(best_end==max(0,vapply(best,"[[",0.0,"finish")) && best_end>=bound,"ERR_SOLUTION_CHECK")
  }
  proven <- is.null(stop) || (!ranked && best_end==bound)
  status <- if(proven && !is.null(best)) "OK" else if(proven) "INFEASIBLE" else if(is.null(best)) "NOT_SOLVED" else "FEASIBLE"
  lb <- if(status=="OK") best_end else if(status!="INFEASIBLE") bound
  out <- list(status=status,optimal=status=="OK",schedule=best,finish_day=if(!is.null(best)) best_end,
    lower_bound=lb,absolute_gap=if(!is.null(best)) best_end-lb,nodes_explored=examined,
    termination=if(!ranked && best_end==bound) "BOUND_MATCH" else if(is.null(stop)) "EXHAUSTED" else stop)
  if (ranked) {
    out$objective <- as.list(priority)
    out$lower_bound <- if (priority[1]=="makespan") bound else 0
    if (!is.null(best)) {
      values <- score_plan(best,best_end)
      out$objective_values <- lapply(values,.p_txt)
      lower <- if (proven) values[1] else out$lower_bound*1e6
      out$absolute_gap <- .p_txt(values[1]-lower)
      out$lower_bound <- .p_txt(lower)
    }
  }
  if(status!="OK") out$code <- if(status=="INFEASIBLE") "ERR_NO_FEASIBLE_SCHEDULE" else "ERR_SEARCH_LIMIT"
  out
}
