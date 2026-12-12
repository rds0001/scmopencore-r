# Time-expanded complete kits. Binary candidates share a dated stock pool.
.project_kits <- function(requirements,opening,receipts,prerequisites,site_windows,horizon_day,
                          kits,substitutions,allocations,policy) {
  h <- .p_day(horizon_day)
  empty <- stats::setNames(list(),character())
  default <- function(x,v) if(is.null(x)) v else x
  projects <- .p_named(kits)
  event <- function(r) list(t=.p_day(r$day),m=.p_id(r$material),q=.p_dec(r$qty))
  op <- .p_map(opening,.p_dec)
  supply <- c(lapply(names(op),function(k)list(t=0L,m=k,q=op[[k]])),lapply(.p_named(receipts),event))
  reserved <- external <- list()
  owned <- lapply(projects,function(k) list())
  for(r in .p_named(allocations)) {
    e <- event(r)
    .p_check(e$t<=h,"ERR_ALLOCATION_HORIZON")
    reserved[[length(reserved)+1L]] <- e
    owner <- r$kit_id
    if(is.null(owner)) external[[length(external)+1L]] <- e else {
      .p_check(owner %in% names(projects),"ERR_ALLOCATION_OWNER")
      owned[[owner]][[length(owned[[owner]])+1L]] <- e
    }
  }
  balance <- function(events,t) {
    v <- empty
    for(e in events) if(e$t<=t) v[[e$m]] <- .p_limit(.c_get(v,e$m)+e$q)
    v
  }
  all_events <- c(supply,reserved)
  dates <- sort(unique(c(0L,h,vapply(all_events,"[[",0L,"t"))))
  dates <- dates[dates<=h]
  materials <- unique(vapply(all_events,"[[","","m"))
  free <- list()
  for(i in seq_along(dates)) {
    s <- balance(supply,dates[i])
    b <- balance(reserved,dates[i])
    v <- stats::setNames(lapply(materials,function(m).c_get(s,m)-.c_get(b,m)),materials)
    if(any(unlist(v)<0)) return(list(status="INFEASIBLE",code="ERR_BOUND_STOCK_SHORTFALL",day=dates[i]))
    free[[i]] <- v
  }
  rules <- .p_named(substitutions)
  for(rid in names(rules)) {
    r <- rules[[rid]]
    r$start <- .p_day(default(r$valid_from,0))
    r$end <- if(is.null(r$valid_to)) Inf else .p_day(r$valid_to)
    .p_check(r$start<r$end,"ERR_KIT_RULE_WINDOW")
    r$required <- .p_id(r$required)
    r$provided <- .p_id(r$provided)
    r$rate <- .p_dec(r$units_per_required)
    .p_check(r$required!=r$provided && r$rate>0 && "qualified" %in% names(r) &&
             (is.null(r$qualified)||.ec_bool(r$qualified)) && (is.null(r$kit_id)||r$kit_id %in% names(projects)),"ERR_KIT_SUBSTITUTION")
    r$extras <- .p_map(r$extras,.p_dec)
    rules[[rid]] <- r
  }
  windows <- function(rows) lapply(rows,function(w) {
    v <- c(.p_day(w$start),.p_day(w$end))
    .p_check(v[1]<v[2],"ERR_SITE_WINDOW")
    v
  })
  common <- windows(site_windows)
  variants <- list()
  reasons <- empty
  for(k in .p_sort(names(projects))) {
    r <- projects[[k]]
    required <- .p_map(default(r$requirements,requirements),.p_dec)
    if(policy=="ignore") required <- Filter(function(q)q>0,required)
    .p_check(length(required)>0L && all(unlist(required)>0),"ERR_KIT_REQUIREMENTS")
    flags <- c(prerequisites,r$prerequisites)
    missing <- vapply(flags,is.null,FALSE)
    gate <- max(c(0L,vapply(flags[!missing],.p_day,0L)))
    unknown <- as.list(.p_sort(unique(names(flags)[missing])))
    local <- if("site_windows" %in% names(r)) windows(r$site_windows) else common
    calendar <- sort(unique(c(dates,gate,vapply(c(common,local),"[",0L,1L),vapply(rules,"[[",0L,"start"))))
    reasons[[k]] <- list(unknown_gates=unknown,prerequisite_ready_day=gate,usable_window=FALSE)
    for(t in calendar) {
      open <- function(ws) any(vapply(ws,function(w)w[1]<=t && t<w[2],FALSE))
      if(t<gate||t>h||!open(common)||!open(local)) next
      reasons[[k]]$usable_window <- TRUE
      partial <- list(list(physical=empty,applied=empty,certain=!length(unknown)))
      for(slot in .p_sort(names(required))) {
        n <- required[[slot]]
        choices <- list(list(parts=stats::setNames(list(n),slot),certain=TRUE))
        for(rid in .p_sort(names(rules))) {
          sub <- rules[[rid]]
          if(sub$required!=slot || (!is.null(sub$kit_id) && sub$kit_id!=k) || identical(sub$qualified,FALSE) || t<sub$start || t>=sub$end) next
          phys <- sub$extras
          key <- sub$provided
          phys[[key]] <- .p_limit(.c_get(phys,key)+.p_ratio(n,sub$rate,1e6))
          choices[[length(choices)+1L]] <- list(parts=phys,id=rid,certain=isTRUE(sub$qualified))
        }
        expanded <- list()
        for(prev in partial) for(ch in choices) {
          v <- prev
          for(m in names(ch$parts)) v$physical[[m]] <- .p_limit(.c_get(v$physical,m)+ch$parts[[m]])
          if(!is.null(ch$id)) v$applied[[slot]] <- ch$id
          v$certain <- prev$certain && ch$certain
          expanded[[length(expanded)+1L]] <- v
        }
        partial <- expanded
      }
      hold <- balance(owned[[k]],t)
      for(v in partial) {
        use <- take <- empty
        for(m in names(v$physical)) {
          n <- v$physical[[m]]
          q <- min(n,.c_get(hold,m))
          if(.c_get(hold,m)>0) take[[m]] <- q
          if(n>q) use[[m]] <- n-q
        }
        materials <- union(materials,names(v$physical))
        variants[[length(variants)+1L]] <- list(kit=k,day=t,materials=v$physical,substitutions=v$applied,
             reserved_used=take,free=use,certain=v$certain)
      }
    }
  }
  materials <- .p_sort(materials)
  end <- c(dates[-1L]-1L,h)
  matkey <- function(m,i) paste0("m",match(m,materials)-1L,"t",dates[i])
  kitkey <- function(k) paste0("kit",match(k,.p_sort(names(projects)))-1L)
  caps <- empty
  for(k in names(projects)) caps[[kitkey(k)]] <- 1
  for(i in seq_along(end)) for(m in materials)
    caps[[matkey(m,i)]] <- .p_txt(.c_get(free[[i]],m))
  orders <- lapply(seq_along(variants),function(i) {
    v <- variants[[i]]
    use <- stats::setNames(list(1),kitkey(v$kit))
    for(j in which(v$day<=end)) for(m in names(v$free)) use[[matkey(m,j)]] <- .p_txt(v$free[[m]])
    list(id=sprintf("%012d",i-1L),tier=0L,mandatory=FALSE,margin=-v$day,requirements=use)
  })
  public <- function(x) if(length(x)) lapply(x[.p_sort(names(x))],.p_txt) else empty
  solve <- function(possible) {
    admissible <- if(possible) orders else orders[vapply(variants,"[[",FALSE,"certain")]
    res <- allocation_optimize(caps,unname(admissible))
    if(res$status!="OK") return(c(list(status=res$status),res$value))
    choices <- variants[as.integer(unlist(res$value$selected))+1L]
    stock <- stats::setNames(lapply(materials,function(m).c_get(free[[length(end)]],m)),materials)
    hold <- lapply(owned,balance,t=h)
    assignments <- empty
    for(v in choices) {
      k <- v$kit
      assignments[[k]] <- list(day=v$day,materials=public(v$materials),reserved_used=public(v$reserved_used),substitutions=v$substitutions)
      for(m in names(v$free)) stock[[m]] <- stock[[m]]-v$free[[m]]
      for(m in names(v$reserved_used)) hold[[k]][[m]] <- hold[[k]][[m]]-v$reserved_used[[m]]
    }
    remain <- free
    for(i in seq_along(end)) {
      for(v in choices) if(v$day<=end[i]) for(m in names(v$free)) remain[[i]][[m]] <- .c_get(remain[[i]],m)-v$free[[m]]
      .p_check(all(unlist(remain[[i]])>=0),"ERR_SOLUTION_CHECK")
    }
    miss <- empty
    for(k in setdiff(names(reasons),names(assignments))) {
      blockers <- character()
      for(v in variants) if(v$kit==k && (possible||v$certain)) for(i in which(v$day<=end))
        for(m in names(v$free)) if(.c_get(remain[[i]],m)<v$free[[m]]) blockers <- union(blockers,m)
      miss[[k]] <- c(reasons[[k]],list(limiting_materials=as.list(.p_sort(blockers))))
    }
    timing <- vapply(choices,"[[",0L,"day")
    nonempty <- hold[lengths(hold)>0]
    list(complete_kits=length(choices),earliest_ready=if(length(timing)) min(timing) else NULL,
         sum_ready_days=sum(timing),assignments=assignments,remaining_free=public(stock),
         remaining_reserved=if(length(nonempty)) lapply(nonempty,public) else empty,
         external_reserved=public(balance(external,h)),unassigned=miss)
  }
  plan <- solve(FALSE)
  if(is.null(plan$status) && any(!vapply(variants,"[[",FALSE,"certain"))) {
    hopeful <- solve(TRUE)
    if(!is.null(hopeful$status)) return(hopeful)
    if(hopeful$complete_kits!=plan$complete_kits || hopeful$sum_ready_days!=plan$sum_ready_days)
      return(list(status="UNDETERMINED",code="ERR_KIT_QUALIFICATION_UNKNOWN",qualified_plan=plan,
                  optimistic_bound=hopeful[c("complete_kits","sum_ready_days")]))
  }
  plan
}
