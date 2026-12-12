# Shared-start technician routing, role assignments and on-board spare withdrawals.
.crew_ids <- function(x) {
  .p_check(is.list(x) || is.character(x))
  ids <- unname(vapply(x,.p_id,""))
  .p_check(!anyDuplicated(ids))
  ids
}
.crew_kit <- function(x) {
  .p_check(is.list(x) || is.numeric(x))
  if (length(x)) .p_check(!is.null(names(x)) && !anyDuplicated(names(x)))
  q <- vapply(x,function(v) {
    value <- .p_dec(v)/1e6
    .p_day(value)
  },0L)
  q[q>0]
}

.crew_dispatch <- function(tasks,fleet,travel_time,distance) {
  js <- .p_sort(names(tasks))
  ps <- .p_sort(names(fleet))
  n <- length(js)
  nt <- length(ps)
  empty <- function() stats::setNames(list(),character())
  named <- function(ids) stats::setNames(lapply(ids,function(k) empty()),ids)
  bad <- list(status="INFEASIBLE",code="ERR_NO_SERVICE_ROUTE")
  skill <- fixed <- roles <- needed <- named(js)
  size <- dur <- lower <- upper <- stats::setNames(integer(n),js)
  loc <- stats::setNames(character(n),js)
  for(j in js) {
    r <- tasks[[j]]
    raw <- .p_named(if(is.null(r$roles)) list() else r$roles)
    roles[[j]] <- lapply(raw[.p_sort(names(raw))],function(role) .crew_ids(role$skills))
    size[j] <- .p_day(if(is.null(r$crew_size)) max(1L,length(raw)) else r$crew_size)
    skill[[j]] <- .crew_ids(r$skills)
    required <- if(is.null(r$fixed_technicians)) character() else .crew_ids(r$fixed_technicians)
    if(!is.null(r$fixed_team)) required <- union(required,.p_id(r$fixed_team))
    fixed[[j]] <- required
    .p_check(all(required %in% ps) && size[j]>=1L)
    dur[j] <- .p_day(r$duration)
    loc[j] <- .p_id(r$location)
    lo <- .p_day(r$earliest)
    last <- .p_day(r$latest)
    .p_check(lo<=last && dur[j]>0)
    hi <- min(last,.p_day(r$sla_finish)-dur[j])
    if("shutdown" %in% names(r)) {
      .p_check(length(r$shutdown)==2L)
      shut <- vapply(r$shutdown,.p_day,0L)
      .p_check(shut[1]<=shut[2])
      lo <- max(lo,shut[1]); hi <- min(hi,shut[2]-dur[j])
    }
    if("fixed_start" %in% names(r)) {
      t <- .p_day(r$fixed_start)
      lo <- max(lo,t); hi <- min(hi,t)
    }
    lower[j] <- lo; upper[j] <- hi
    needed[[j]] <- .crew_kit(r$spares_required)
  }
  kit <- skills <- named(ps)
  depot <- stats::setNames(character(nt),ps)
  shift_start <- shift_end <- stats::setNames(integer(nt),ps)
  for(p in ps) {
    r <- fleet[[p]]
    depot[p] <- .p_id(r$depot)
    skills[[p]] <- .crew_ids(r$skills)
    kit[[p]] <- .crew_kit(r$spares)
    shift_start[p] <- .p_day(r$shift_start)
    shift_end[p] <- .p_day(r$shift_end)
    .p_check(shift_start[p]<=shift_end[p])
  }
  places <- unique(c(unname(loc),unname(depot)))
  times <- price <- matrix(0,length(places),length(places),dimnames=list(places,places))
  for(a in places) for(b in places) {
    times[a,b] <- .p_day(travel_time[[a]][[b]])
    price[a,b] <- .p_dec(distance[[a]][[b]])/1e6
  }
  if(any(lower>upper | size>nt | lengths(fixed)>size | lengths(roles)>size)) return(bad)

  low <- high <- cost <- numeric()
  constraints <- list()
  variable <- function(lo,hi,price=0) {
    low <<- c(low,unname(lo)); high <<- c(high,unname(hi)); cost <<- c(cost,unname(price))
    length(low)
  }
  constrain <- function(idx,val,sense,rhs) {
    for(sign in switch(sense,"="=c(1,-1),"<="=1,">="=-1))
      constraints[[length(constraints)+1L]] <<- list(index=idx,coef=val,sign=sign,rhs=rhs)
  }
  start <- stats::setNames(vapply(js,function(j) variable(lower[j],upper[j]),0L),js)
  visit <- matrix(0L,n,nt,dimnames=list(js,ps))
  for(j in js) for(p in rev(ps)) visit[j,p] <- variable(as.integer(p %in% fixed[[j]]),1)
  rolevars <- issues <- named(js)
  for(j in js) {
    constrain(visit[j,],rep(1,nt),"=",size[j])
    for(s in .p_sort(skill[[j]])) {
      team <- ps[vapply(skills,function(q) s %in% q,FALSE)]
      constrain(visit[j,team],rep(1,length(team)),">=",1)
    }
    for(role in names(roles[[j]])) {
      eligible <- rev(ps)[vapply(skills[rev(ps)],function(q) all(roles[[j]][[role]] %in% q),FALSE)]
      vars <- stats::setNames(vapply(eligible,function(p) variable(0,1),0L),eligible)
      rolevars[[j]][[role]] <- vars
      constrain(vars,rep(1,length(vars)),"=",1)
    }
    for(p in ps) {
      ids <- unlist(lapply(rolevars[[j]],function(x) x[names(x)==p]),use.names=FALSE)
      constrain(c(ids,visit[j,p]),c(rep(1,length(ids)),-1),"<=",0)
    }
    for(m in .p_sort(names(needed[[j]]))) {
      q <- needed[[j]][[m]]
      vars <- integer()
      for(p in rev(ps)) {
        if(!m %in% names(kit[[p]])) next
        cap <- min(q,kit[[p]][[m]])
        v <- variable(0,cap)
        vars[p] <- v
        constrain(c(v,visit[j,p]),c(1,-cap),"<=",0)
      }
      issues[[j]][[m]] <- vars
      constrain(vars,rep(1,length(vars)),"=",q)
    }
  }
  for(p in ps) for(m in .p_sort(names(kit[[p]]))) {
    ids <- unlist(lapply(issues,function(parts) {
      x <- parts[[m]]
      x[names(x)==p]
    }),use.names=FALSE)
    constrain(ids,rep(1,length(ids)),"<=",kit[[p]][[m]])
  }
  # Zero is the depot. Positive job numbers retain their external identifier separately.
  for(p in ps) {
    outgoing <- incoming <- vector("list",n+1L)
    for(a in 0:n) for(b in 0:n) {
      if(a==b) next
      src <- if(a==0L) depot[p] else loc[a]
      dst <- if(b==0L) depot[p] else loc[b]
      travel <- times[src,dst]
      earliest <- if(a==0L) shift_start[p] else lower[a]+dur[a]
      latest <- if(b==0L) shift_end[p] else upper[b]
      if(earliest+travel>latest) next
      v <- variable(0,1,price[src,dst])
      outgoing[[a+1L]] <- c(outgoing[[a+1L]],v)
      incoming[[b+1L]] <- c(incoming[[b+1L]],v)
      idx <- integer(); coef <- numeric()
      k <- travel
      if(a==0L) {
        k <- k+shift_start[p]; latest_a <- shift_start[p]
      } else {
        idx <- c(idx,start[a]); coef <- c(coef,1)
        k <- k+dur[a]; latest_a <- upper[a]+dur[a]
      }
      if(b==0L) {
        k <- k-shift_end[p]; earliest_b <- shift_end[p]
      } else {
        idx <- c(idx,start[b]); coef <- c(coef,-1)
        earliest_b <- lower[b]
      }
      relax <- max(0,latest_a+travel-earliest_b)
      constrain(c(idx,v),c(coef,relax),"<=",relax-k)
    }
    constrain(outgoing[[1L]],rep(1,length(outgoing[[1L]])),"<=",1)
    for(j in seq_len(n)) for(flow in list(outgoing[[j+1L]],incoming[[j+1L]]))
      constrain(c(flow,visit[j,p]),c(rep(1,length(flow)),-1),"=",0)
  }
  keys <- as.character(seq_along(low))
  rows <- lapply(constraints,function(row) {
    a <- numeric(length(low)); a[row$index] <- row$coef
    list(sign=row$sign,rhs=unname(row$rhs),nominal=stats::setNames(a,keys),widths=list(),groups=list())
  })
  fit <- .robust_optimise(list(keys=keys,lower=low,upper=high,integer=seq_along(low),
                              sense="min",cost=cost,rows=rows))
  if(fit$solver_status=="INFEASIBLE") return(bad)
  if(fit$solver_status!="OPTIMAL") return(list(status="NOT_SOLVED",code=paste0("ERR_CREW_",fit$solver_status)))
  values <- as.integer(unlist(fit$decision,use.names=FALSE))
  starts <- stats::setNames(values[start],js)
  finish <- starts+dur
  crews <- assigned <- issued <- arrivals <- named(js)
  for(j in js) {
    team <- ps[values[visit[j,]]>0]
    crews[[j]] <- as.list(team)
    for(role in names(rolevars[[j]])) {
      z <- rolevars[[j]][[role]]
      p <- names(z)[values[z]>0]
      .p_check(length(p)==1L && p %in% team && all(roles[[j]][[role]] %in% skills[[p]]),"ERR_CREW_REPLAY")
      assigned[[j]][[role]] <- p
    }
    .p_check(length(team)==size[j] && all(fixed[[j]] %in% team) &&
             all(skill[[j]] %in% unlist(skills[team],use.names=FALSE)) && !anyDuplicated(unlist(assigned[[j]])),
             "ERR_CREW_REPLAY")
    for(m in names(issues[[j]])) {
      z <- issues[[j]][[m]]
      .p_check(sum(values[z])==needed[[j]][[m]], "ERR_CREW_REPLAY")
      for(p in names(z)[values[z]>0]) {
        .p_check(p %in% team,"ERR_CREW_REPLAY")
        issued[[j]][[p]][[m]] <- values[z[p]]
      }
    }
  }
  routes <- returns <- technician_time <- named(ps)
  total <- 0
  for(p in ps) {
    route <- js[values[visit[,p]]>0]
    route <- route[order(starts[route],method="radix")]
    t <- shift_start[p]; at <- depot[p]; store <- kit[[p]]
    travel <- work <- waiting <- 0
    for(j in route) {
      arrive <- unname(t+times[at,loc[j]])
      .p_check(arrive<=starts[j],"ERR_CREW_REPLAY")
      arrivals[[j]][[p]] <- arrive
      total <- total+price[at,loc[j]]
      travel <- travel+times[at,loc[j]]
      work <- work+dur[j]
      waiting <- waiting+starts[j]-arrive
      for(m in names(issued[[j]][[p]])) {
        store[m] <- store[m]-issued[[j]][[p]][[m]]
        .p_check(store[m]>=0,"ERR_CREW_REPLAY")
      }
      t <- finish[j]; at <- loc[j]
    }
    if(length(route)) {
      t <- t+times[at,depot[p]]
      travel <- travel+times[at,depot[p]]
      total <- total+price[at,depot[p]]
    }
    elapsed <- t-shift_start[p]
    .p_check(travel+work+waiting==elapsed,"ERR_CREW_REPLAY")
    technician_time[[p]] <- list(travel=unname(travel),service=unname(work),waiting=unname(waiting),elapsed=unname(elapsed))
    .p_check(t<=shift_end[p],"ERR_CREW_REPLAY")
    routes[[p]] <- as.list(route); returns[[p]] <- unname(t)
  }
  .p_check(abs(total-fit$objective_value)<=1e-8*max(1,total),"ERR_CREW_REPLAY")
  list(routes=routes,distance=.scm_text(total),start_days=as.list(starts),finish_days=as.list(finish),
       crews=crews,role_assignments=assigned,spare_issues=issued,arrival_days=arrivals,
       return_days=returns,technician_time=technician_time,
       sla_slack=as.list(vapply(tasks[js],function(r) r$sla_finish,0.0)-finish),optimal=TRUE)
}
