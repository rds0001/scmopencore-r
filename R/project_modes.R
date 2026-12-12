# Qualified multi-mode project schedules on the existing finite-calendar solver.
.project_modes <- function(activities, capacities, budgets, needs, opening, receipts, skills, objective) {
  default <- function(x,v) if(is.null(x)) v else x
  priority <- default(objective,"finish_then_cost")
  .p_check(length(priority)==1L && priority %in% c("finish_then_cost","cost_then_finish"), "ERR_PROJECT_OBJECTIVE")
  labels <- function(x) {
    .p_check(is.character(x)||is.list(x),"ERR_PROJECT_SKILL")
    unique(vapply(x,.p_id,""))
  }
  credentials <- .p_map(skills,labels)
  .p_check(all(names(credentials) %in% names(capacities)),"ERR_PROJECT_SKILL")
  tasks <- .p_named(activities)
  possible <- confirmed <- amounts <- lapply(tasks,function(x)list())
  pending <- FALSE
  for (id in names(tasks)) {
    task <- tasks[[id]]
    modes <- .p_named(task$modes)
    target <- task$fixed_mode
    .p_check(is.null(target)||target %in% names(modes),"ERR_FIXED_MODE")
    for (m in names(modes)) {
      o <- modes[[m]]
      flag <- if(!("qualified" %in% names(o))) TRUE else o$qualified
      .p_check(is.null(flag)||.ec_bool(flag),"ERR_MODE_QUALIFICATION")
      amounts[[id]][[m]] <- .p_dec(default(o$cost,0))
      for(r in names(o$skill_requirements)) {
        .p_check(r %in% names(capacities) && .p_dec(default(o$loads[[r]],0))>0,"ERR_PROJECT_SKILL")
        wanted <- labels(o$skill_requirements[[r]])
        if(length(wanted) && !(r %in% names(credentials))) {
          if(isTRUE(flag)) flag <- NULL
        } else if(!all(wanted %in% credentials[[r]])) flag <- FALSE
      }
      if((!is.null(target) && m!=target)||identical(flag,FALSE)) next
      possible[[id]][[m]] <- o
      if(isTRUE(flag)) confirmed[[id]][[m]] <- o else pending <- TRUE
    }
  }
  cost_key <- "project_mode_cost"
  used_names <- c(names(budgets),unlist(lapply(tasks,function(t)unlist(lapply(t$modes,function(m)names(m$budget_use))))))
  while(cost_key %in% used_names) cost_key <- paste0(cost_key,"_")
  optimize <- function(allowed) {
    if(any(lengths(allowed)==0L)) return(list(status="INFEASIBLE",code="ERR_NO_QUALIFIED_SCHEDULE"))
    solve <- function(bound=NULL,end=NULL) {
      rows <- tasks
      for(id in names(rows)) {
        o <- rows[[id]]
        o$modes <- allowed[[id]]
        if(!is.null(bound)) for(m in names(o$modes))
          o$modes[[m]]$budget_use[[cost_key]] <- .p_txt(amounts[[id]][[m]])
        if(!is.null(end)) o$latest_finish <- min(default(o$latest_finish,end),end)
        rows[[id]] <- o
      }
      limits <- budgets
      if(!is.null(bound)) limits[[cost_key]] <- .p_txt(bound)
      .c_calendar(unname(rows),capacities,needs,opening,receipts,budgets=limits)
    }
    plan <- solve()
    if(!is.null(plan$status)) return(plan)
    total <- function(z) .p_limit(sum(vapply(names(z$schedule),function(k)amounts[[k]][[z$schedule[[k]]$mode]],0)))
    upper <- total(plan)
    grid <- lapply(names(tasks),function(k)unlist(amounts[[k]][names(allowed[[k]])],use.names=FALSE))
    lower <- sum(vapply(grid,min,0))
    step <- Reduce(.p_gcd,unlist(lapply(grid,function(v)v-min(v))),init=0)
    if(!step) step <- 1
    end <- if(priority=="finish_then_cost") plan$finish_day else NULL
    while(upper>lower) {
      bound <- lower + ((upper-lower) %/% step %/% 2) * step
      trial <- solve(bound,end)
      if(identical(trial$status,"INFEASIBLE")) lower <- bound+step
      else if(!is.null(trial$status)) return(trial)
      else {
        upper <- total(trial)
        .p_check(upper<=bound,"ERR_SOLUTION_CHECK")
        plan <- trial
      }
    }
    if(!is.null(plan$budget_balance)) {
      plan$budget_balance[[cost_key]] <- NULL
      if(!length(plan$budget_balance)) plan$budget_balance <- NULL
    }
    use <- lapply(capacities,function(v)numeric(length(v)))
    for(k in names(plan$schedule)) {
      r <- plan$schedule[[k]]
      loads <- allowed[[k]][[r$mode]]$loads
      ix <- (r$start+1L):r$finish
      for(res in names(loads)) use[[res]][ix] <- .p_limit(use[[res]][ix]+.p_dec(loads[[res]]))
    }
    tight <- list()
    for(res in .p_sort(names(use))) {
      cap <- vapply(capacities[[res]],.p_dec,0)
      for(t in which(use[[res]]>0 & use[[res]]==cap))
        tight[[length(tight)+1L]] <- list(resource=res,day=t-1L,used=.p_txt(cap[t]),capacity=.p_txt(cap[t]))
    }
    c(plan,list(objective=priority,total_cost=.p_txt(upper),tight_resources=tight))
  }
  plan <- optimize(confirmed)
  if(pending && (is.null(plan$status)||identical(plan$status,"INFEASIBLE"))) {
    hopeful <- optimize(possible)
    if(!is.null(hopeful$status) && !identical(hopeful$status,"INFEASIBLE")) return(hopeful)
    if(is.null(hopeful$status) && (!is.null(plan$status)||plan$finish_day!=hopeful$finish_day||plan$total_cost!=hopeful$total_cost))
      return(list(status="UNDETERMINED",code="ERR_MODE_QUALIFICATION_UNKNOWN",
                  qualified_plan=if(is.null(plan$status)) plan else NULL,optimistic_bound=hopeful[c("finish_day","total_cost")]))
  }
  plan
}
