# Machine-family paths on a finite calendar. Each operation arc includes its complete setup.
.prod_shop <- function(operations,capacities,setups) {
  .p_check(is.list(setups) && all(names(setups) %in% c("machines","time_limit_seconds")))
  deadline <- Inf
  if(!is.null(setups$time_limit_seconds)) {
    limit <- .p_day(setups$time_limit_seconds);.p_check(limit>0)
    deadline <- proc.time()[["elapsed"]]+limit
  }
  tasks <- .ec_named(operations); machines <- setups$machines
  ids <- names(tasks); ms <- .p_sort(names(machines)); resources <- .p_sort(names(capacities))
  .p_check(length(ms)>0L && all(ms %in% resources))
  horizon <- unique(lengths(capacities))
  .p_check(length(horizon)==1L)
  h <- unname(horizon); dates <- seq_len(h)-1L
  cap <- lapply(capacities,function(q) .c_vec(q,parse=.scm_nonnegative))
  pred <- lapply(tasks,function(r) vapply(r$predecessors,.p_id,""))
  .p_check(all(unlist(pred,use.names=FALSE) %in% ids) && !any(vapply(pred,anyDuplicated,0L)))
  .p_topology(pred,"ERR_PROJECT_CYCLE")
  initial <- vapply(machines,function(r) .p_id(r$initial_family),"")
  family <- vapply(tasks,function(r) .p_id(r$family),"")
  families <- .p_sort(unique(c(initial,family)))
  for(m in ms) {
    .p_check(all(cap[[m]] %in% 0:1))
    trans <- machines[[m]]$transitions
    for(old in names(trans)) for(f in names(trans[[old]])) {
      d <- .p_day(trans[[old]][[f]])
      .p_check(f!=old || d==0)
    }
  }
  no <- list(status="INFEASIBLE",code="ERR_NO_FEASIBLE_SCHEDULE")
  if(!length(tasks)) return(list(schedule=stats::setNames(list(),character()),finish_day=0L,optimal=TRUE))
  node <- function(m,t,f) ((match(m,ms)-1L)*length(families)+match(f,families)-1L)*h+t+1L
  states <- length(ms)*length(families)*h
  directions <- c(rep("=",states),rep("<=",length(resources)*h))
  rhs <- c(numeric(states),unlist(cap[resources],use.names=FALSE))
  for(m in ms) if(h>0L) rhs[node(m,0,initial[[m]])] <- 1
  columns <- list()
  arc <- function(m,a,old,b,f,extra_r=integer(),extra_v=numeric()) {
    rr <- c(node(m,a,old),if(b<h) node(m,b,f),extra_r)
    vv <- c(1,if(b<h) -1,extra_v)
    id <- length(columns)+1L
    columns[[id]] <<- cbind(rr,id,vv)
    id
  }
  for(m in ms) for(f in families) for(t in dates) arc(m,t,f,t+1L,f)
  groups <- choices <- list()
  for(j in ids) {
    r <- tasks[[j]]; f <- family[[j]]; ready <- .p_day(r$ready_day)
    latest <- if(is.null(r$latest_finish)) h else min(h,.p_day(r$latest_finish))
    if(!is.null(r$fixed_start)) .p_day(r$fixed_start)
    modes <- .ec_named(r$modes)
    .p_check(is.null(r$fixed_mode)||r$fixed_mode %in% names(modes))
    for(mk in names(modes)) {
      mode <- modes[[mk]]; m <- .p_id(mode$machine); dur <- .p_day(mode$duration)
      loads <- .p_map(mode$loads,.p_dec)
      prep <- .p_map(if(is.null(mode$setup_loads)) list() else mode$setup_loads,.p_dec)
      .p_check(m %in% ms && dur>0L && .c_get(loads,m)==1e6 && all(c(names(loads),names(prep)) %in% resources))
      .p_check(is.null(prep[[m]])||prep[[m]]==1e6)
      .p_check(all(vapply(setdiff(ms,m),function(k) .c_get(loads,k)==0 && .c_get(prep,k)==0,FALSE)))
      prep[[m]] <- 1e6
      if(!is.null(r$fixed_mode) && r$fixed_mode!=mk) next
      for(old in families) {
        s <- if(old==f) 0L else machines[[m]]$transitions[[old]][[f]]
        if(is.null(s) || ready+as.double(s)+dur>latest) next
        for(t in seq.int(ready,latest-s-dur)) {
          start <- t+s; end <- start+dur
          if(!is.null(r$fixed_start) && start!=r$fixed_start) next
          rr <- integer(); vv <- numeric(); feasible <- TRUE
          for(stage in list(list(days=if(s>0) seq.int(t+1L,start) else integer(),loads=prep),
                            list(days=seq.int(start+1L,end),loads=loads))) {
            for(k in names(stage$loads)) {
              amount <- stage$loads[[k]]/1e6
              if(any(cap[[k]][stage$days]<amount)) feasible <- FALSE
              if(k!=m && amount>0) {
                rr <- c(rr,states+(match(k,resources)-1L)*h+stage$days)
                vv <- c(vv,rep(amount,length(stage$days)))
              }
            }
          }
          if(!feasible) next
          i <- arc(m,t,old,end,f,rr,vv)
          groups[[j]] <- c(groups[[j]],i)
          choices[[as.character(i)]] <- list(mode=mk,machine=m,family=f,old=old,setup_start=t,
            setup_duration=s,start=start,finish=end,prep=prep,loads=loads)
        }
      }
    }
    if(!length(groups[[j]])) return(no)
  }
  last <- length(columns)+1L
  entries <- columns
  add <- function(i,v,dir,b) {
    directions <<- c(directions,dir); rhs <<- c(rhs,b)
    entries[[length(entries)+1L]] <<- cbind(rep(length(rhs),length(i)),i,v)
  }
  values <- function(i,k) vapply(choices[as.character(i)],"[[",0.0,k)
  for(j in ids) {
    ix <- groups[[j]]
    add(ix,rep(1,length(ix)),"=",1)
    add(c(ix,last),c(values(ix,"finish"),-1),"<=",0)
    for(p in pred[[j]]) {
      pv <- groups[[p]]
      add(c(pv,ix),c(values(pv,"finish"),-values(ix,"setup_start")),"<=",0)
    }
  }
  solve <- function(obj) {
    mat <- do.call(rbind,entries)
    mat <- mat[mat[,3]!=0,,drop=FALSE]
    present <- sort(unique(mat[,1]))
    mat[,1] <- match(mat[,1],present)
    remaining <- deadline-proc.time()[["elapsed"]]
    if(remaining<=0) return(list(status=7L))
    lpSolve::lp("min",obj,const.dir=directions[present],const.rhs=rhs[present],dense.const=mat,
                timeout=if(is.finite(remaining)) ceiling(remaining) else 0L,
                binary.vec=seq_len(last-1L),int.vec=last)
  }
  obj <- numeric(last);obj[last] <- 1
  fit <- solve(obj)
  if(fit$status==2L) return(no)
  failed <- list(status="NOT_SOLVED",code="ERR_SCHEDULE_SOLVER")
  if(fit$status!=0L) return(failed)
  best <- round(fit$objval);add(last,1,"=",best)
  chosen <- plan <- stats::setNames(list(),character())
  for(j in ids) {
    ix <- groups[[j]]
    pick <- choices[as.character(ix)]
    ix <- ix[order(values(ix,"start"),vapply(pick,"[[","","mode"),values(ix,"setup_start"),
                   vapply(pick,"[[","","old"),method="radix")]
    if(length(ix)>1L) {
      obj <- numeric(last);obj[ix] <- seq_along(ix)-1L;fit <- solve(obj)
      if(fit$status!=0L) return(failed)
    }
    i <- ix[fit$solution[ix]>0.5]
    .p_check(length(i)==1L,"ERR_SOLUTION_CHECK")
    add(i,1,"=",1);v <- choices[[as.character(i)]]; chosen[[j]] <- v
    plan[[j]] <- v[c("mode","machine","family","setup_start","setup_duration","start","finish")]
  }
  audit <- list()
  for(m in ms) {
    state <- initial[[m]];free <- 0L
    block <- Filter(function(v) v$machine==m,chosen)
    for(j in names(block)[order(vapply(block,"[[",0.0,"setup_start"))]) {
      v <- block[[j]]
      s <- if(state==v$family) 0L else machines[[m]]$transitions[[state]][[v$family]]
      .p_check(v$old==state && !is.null(s) && v$setup_duration==s && free<=v$setup_start &&
                 all(vapply(plan[pred[[j]]],function(r) r$finish<=v$setup_start,FALSE)),"ERR_SOLUTION_CHECK")
      if(s>0) audit[[length(audit)+1L]] <- list(id=as.character(length(audit)),start=v$setup_start,
                              duration=s,loads=lapply(v$prep,.p_txt))
      audit[[length(audit)+1L]] <- list(id=as.character(length(audit)),start=v$start,
                              duration=v$finish-v$start,loads=lapply(v$loads,.p_txt))
      free <- v$finish; state <- v$family
    }
  }
  windows <- lapply(cap,function(arr) lapply(dates,function(t) list(start=t,finish=t+1L,capacity=arr[t+1L])))
  .p_check(schedule_capacity_check(windows,audit)$status=="OK" &&
             max(vapply(plan,"[[",0.0,"finish"))==best,"ERR_SOLUTION_CHECK")
  list(schedule=plan,finish_day=best,optimal=TRUE)
}

.prod_basis <- function(capacities,basis,n) {
  unit <- .p_id(basis$output_unit); defs <- basis$channels
  .p_check(setequal(names(defs),names(capacities)))
  unknown <- character()
  out <- .p_map(capacities,function(q) .c_vec(q,n,TRUE,.scm_nonnegative))
  for(k in names(out)) {
    r <- defs[[k]];den <- .p_id(r$capacity_unit)
    .p_check(identical(r$rate_unit,paste0(unit,"/",den)),"ERR_RESOURCE_UNIT")
    factor <- .c_vec(r$units_per_capacity,n,TRUE,.scm_nonnegative)
    .p_check(all(factor>0) && (is.null(r$qualified)||identical(r$qualified,TRUE)||identical(r$qualified,FALSE)))
    if(is.null(r$qualified)) unknown <- c(unknown,k)
    out[[k]] <- as.list(out[[k]]*factor*as.integer(isTRUE(r$qualified)))
  }
  list(cap=out,unknown=.p_sort(unknown))
}

.prod_execution <- function(operations,as_of,known_at,revisions) {
  at <- .p_day(as_of);known <- if(is.null(known_at)) at else .p_day(known_at)
  rows <- .ec_named(operations);changes <- .p_named(revisions)
  eff <- vapply(changes,function(r) .p_day(r$effective_day),0L)
  pub <- vapply(changes,function(r) .p_day(r$known_day),0L)
  applied <- character(); seen <- list()
  for(i in order(eff,pub,names(changes),method="radix")) {
    r <- changes[[i]];j <- .p_id(r$operation);.p_check(j %in% names(rows))
    if(eff[i]>at || pub[i]>known) next
    .p_check(is.list(r$changes) && all(names(r$changes) %in% c("planned_work","completed_work","consumed_material",
              "actual_start","resource","preemptible","kind","cancellation","arrival_day","frozen_start")))
    for(field in names(r$changes)) {
      key <- list(j,unname(eff[i]),unname(pub[i]),field)
      .p_check(!any(vapply(seen,identical,FALSE,key)),"ERR_AMBIGUOUS_REVISION")
      seen[[length(seen)+1L]] <- key
      rows[[j]][field] <- r$changes[field]
    }
    applied <- c(applied,r$id)
  }
  empty <- stats::setNames(list(),character())
  cancellations <- empty;total <- 0; projection <- list();cancelled <- character()
  for(j in names(rows)) {
    r <- rows[[j]]
    .p_check(identical(r$preemptible,TRUE)||identical(r$preemptible,FALSE))
    .p_check(is.null(r$kind)||r$kind %in% c("travel","work"))
    if(identical(r$kind,"travel")) r$preemptible <- FALSE
    cxl <- r$cancellation
    if(!is.null(cxl)) {
      d <- .p_day(cxl$day);knowledge <- .p_day(cxl$known_day)
      .p_check(identical(cxl$authorized,TRUE)||identical(cxl$authorized,FALSE))
      if(d<=at && knowledge<=known && cxl$authorized) {
        scrap <- .p_map(cxl$scrap_qty,.p_dec)
        used <- .p_map(r$consumed_material,.p_dec)
        .p_check(all(vapply(names(scrap),function(k) scrap[[k]]<=.c_get(used,k),FALSE)))
        cost <- .p_dec(cxl$cost);total <- .p_limit(total+cost)
        cancellations[[j]] <- list(cost=.p_txt(cost),scrap_qty=lapply(scrap,.p_txt))
        cancelled <- c(cancelled,j)
      }
    }
    projection[[j]] <- r[c("id","planned_work","completed_work","consumed_material","actual_start","resource","preemptible")]
  }
  base <- schedule_execution_bindings(unname(projection),at)
  .p_check(base$status=="OK")
  remaining <- base$value$remaining_work
  bindings <- list()
  for(j in names(rows)) {
    r <- rows[[j]];left <- remaining[[j]]
    started <- !is.null(r$actual_start);travel <- identical(r$kind,"travel")
    if(j %in% cancelled && !(travel && started)) { remaining[[j]] <- 0L;next }
    a <- b <- NULL
    if(started && left>0 && (travel || !r$preemptible)) {
      a <- at;b <- as.double(at)+left
      if(travel && !is.null(r$arrival_day)) { b <- .p_day(r$arrival_day);.p_check(b>at) }
    } else if(!started && left>0 && !is.null(r$frozen_start)) {
      a <- .p_day(r$frozen_start);.p_check(a>=at);b <- as.double(a)+left
    }
    if(!is.null(a) && b>a) bindings[[length(bindings)+1L]] <- list(id=j,resource=.p_id(r$resource),start=a,finish=b)
  }
  list(bindings=bindings,remaining_work=remaining,consumed_material=base$value$consumed_material,
       cancellations=cancellations,cancellation_cost=.p_txt(total),applied_revisions=as.list(applied))
}

.prod_dispatch <- function(jobs,calendar,rule,state) {
  .p_check(rule %in% c("edd","fifo","spt","critical_ratio"))
  resource <- .p_id(state$resource);at <- .p_day(state$as_of)
  days <- sort(unique(vapply(calendar,.p_day,0L)));days <- days[days>=at]
  end <- if(length(days)) max(days) else at-1L
  stock <- .p_map(state$opening,.p_dec)
  arrivals <- .p_named(state$receipts)
  dates <- vapply(arrivals,function(r) .p_day(r$day),0L)
  for(r in arrivals) { .p_id(r$material);.p_dec(r$qty) }
  .p_check(all(dates>=at))
  bindings <- list()
  for(r in .ec_named(state$bindings)) {
    a <- .p_day(r$start);b <- .p_day(r$finish);res <- .p_id(r$resource)
    .p_check(a<b)
    if(res==resource && b>at) bindings[[length(bindings)+1L]] <- list(id=r$id,resource=res,start=a,finish=b)
  }
  intervals <- bindings[order(vapply(bindings,"[[",0.0,"start"))]
  blocked <- numeric();prev <- -1
  for(r in intervals) {
    .p_check(r$start>=prev,"ERR_CONFLICTING_BINDINGS")
    blocked <- c(blocked,days[days>=r$start & days<r$finish]);prev <- r$finish
  }
  pending <- .ec_named(jobs)
  pending <- pending[setdiff(names(pending),vapply(bindings,"[[","","id"))]
  for(j in names(pending)) {
    r <- pending[[j]];.p_day(r$ready_day);.p_day(r$due_day);.p_check(.p_day(r$duration)>0L)
    pending[[j]]$materials <- .p_map(r$materials,.p_dec)
  }
  enough <- function(r) all(vapply(names(r$materials),function(m) .c_get(stock,m)>=r$materials[[m]],FALSE))
  plan <- withdrawals <- list()
  for(t in sort(unique(c(days,dates[dates<=end])))) {
    for(r in arrivals[dates==t]) stock[[r$material]] <- .p_limit(.c_get(stock,r$material)+.p_dec(r$qty))
    if(!t %in% days || t %in% blocked) next
    eligible <- Filter(function(r) r$ready_day<=t && r$duration<=length(days) &&
      all(seq.int(t,length.out=r$duration) %in% setdiff(days,blocked)) && enough(r),pending)
    if(!length(eligible)) next
    ranks <- vapply(eligible,function(r) switch(rule,fifo=r$ready_day,edd=r$due_day,
                 spt=r$duration,critical_ratio=(r$due_day-t)/r$duration),0.0)
    tied <- .p_sort(names(ranks)[ranks==min(ranks)])
    j <- tied[1];r <- pending[[j]];pending[[j]] <- NULL
    finish <- as.double(t)+r$duration;blocked <- c(blocked,seq.int(t,length.out=r$duration))
    for(m in .p_sort(names(r$materials))) {
      q <- r$materials[[m]];stock[[m]] <- .c_get(stock,m)-q
      withdrawals[[length(withdrawals)+1L]] <- list(day=t,job=j,material=m,qty=.p_txt(q))
    }
    plan[[length(plan)+1L]] <- list(id=j,start=unname(t),finish=unname(finish),tied=as.list(tied))
  }
  reasons <- stats::setNames(lapply(pending,function(r) if(r$ready_day>end) "RELEASE" else
                              if(!enough(r)) "MATERIAL" else "CALENDAR"),as.character(names(pending)))
  list(schedule=plan,unscheduled=as.list(names(pending)),complete=!length(pending),bindings=bindings,
       withdrawals=withdrawals,ending_inventory=lapply(stock,.p_txt),reasons=reasons)
}
