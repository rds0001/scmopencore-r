# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.nc_trace <- function(routes,stops,trucks,time) {
  out <- stats::setNames(list(),character())
  for(k in names(routes)) {
    v <- trucks[[k]];mass <- .p_dec(v$initial_load);volume <- v$vol_open;loc <- v$depot;t <- .p_day(v$shift_start)
    visits <- list()
    for(id in unlist(routes[[k]],use.names=FALSE)) {
      r <- stops[[id]];n <- r$location;arrival <- .nc_end(t,.p_day(time[[loc]][[n]]),v$rests);start <- .nc_start(max(arrival,.p_day(r$earliest)),.p_day(r$duration),v$rests)
      t <- start+.p_day(r$duration);mass <- mass+.p_dec(r$load_change,FALSE);volume <- volume+.p_dec(.mb_value(r$volume_change,0),FALSE)
      .p_check(start<=r$latest && mass>=0 && mass<=.p_dec(v$capacity) && volume>=0 && volume<=v$vol_cap,"ERR_SOLUTION_CHECK")
      visits[[length(visits)+1L]] <- list(stop=id,arrival=arrival,start=start,finish=t,mass=.p_txt(mass),volume=.p_txt(volume))
      loc <- n
    }
    home <- if(length(visits)) .nc_end(t,.p_day(time[[loc]][[v$depot]]),v$rests) else t
    .p_check(home<=v$shift_end,"ERR_SOLUTION_CHECK");out[[k]] <- list(visits=visits,return_day=home)
  }
  out
}

.nc_shared_flow <- function(src,dst,arcs,departures,groups) {
  groups <- .p_named(groups);n <- length(arcs);ix <- vapply(arcs,"[[","","id")
  for(r in groups) {
    ds <- vapply(r$departures,.p_id,"")
    .p_check(length(ds)>0 && !anyDuplicated(ds) && all(ds %in% names(departures)),"ERR_SHARED_CAPACITY");.p_day(r$capacity)
  }
  if(!n) {
    if(any(vapply(union(names(src),names(dst)),function(k) .c_get(src,k)!=.c_get(dst,k),TRUE))) return(list(status="INFEASIBLE",value=list(code="ERR_INFEASIBLE_FLOW")))
    return(list(status="OK",value=list(cost="0",flow=list(),shared_usage=stats::setNames(list(),character()))))
  }
  from <- vapply(arcs,"[[","","from");to <- vapply(arcs,"[[","","to");nodes <- .p_sort(unique(c(from,to,names(src),names(dst))))
  cap <- vapply(arcs,function(r) as.double(.p_day(r$capacity)),0);cost <- vapply(arcs,function(r) .p_dec(r$cost),0)
  bal <- matrix(0,length(nodes),n);j <- seq_len(n)
  bal[cbind(match(from,nodes),j)] <- 1;bal[cbind(match(to,nodes),j)] <- -1
  mat <- rbind(bal,diag(n));signs <- c(rep("=",length(nodes)),rep("<=",n))
  rhs <- c(vapply(nodes,function(k) .c_get(src,k)-.c_get(dst,k),0),cap)
  for(r in groups) {
    v <- numeric(n);v[match(paste0("d:",unlist(r$departures)),ix)] <- 1
    mat <- rbind(mat,v);rhs <- c(rhs,r$capacity);signs <- c(signs,"<=")
  }
  physical_n <- n
  for(k in names(departures)) {
    r <- departures[[k]]
    if(!any(c('minimum_qty','fixed_cost') %in% names(r))) next
    j <- match(paste0('d:',k),ix);n <- n+1L
    mat <- cbind(mat,0);cost <- c(cost,.p_dec(.mb_value(r$fixed_cost,0)));cap <- c(cap,1)
    flag <- high <- low <- numeric(n);flag[n] <- 1;high[j] <- low[j] <- 1
    high[n] <- -cap[j];low[n] <- -max(1,.p_day(.mb_value(r$minimum_qty,1L)))
    mat <- rbind(mat,flag,high,low);signs <- c(signs,'<=','<=','>=');rhs <- c(rhs,1,0,0)
  }
  g <- Reduce(.p_gcd,cost,init=0);primary <- if(g>0) cost/g else cost
  .p_check(sum(abs(primary)*cap)<2^43,"ERR_SOLVER_SCALE")
  goals <- list(primary)
  for(k in .p_sort(names(departures))) {
    i <- match(paste0("d:",k),ix)
    if(cap[i]>0) {o <- numeric(n);o[i] <- 1;goals[[length(goals)+1L]] <- o}
  }
  for(look in seq_along(goals)) {
    target <- goals[[look]];fit <- lpSolve::lp("min",target,mat,signs,rhs,all.int=TRUE,scale=0)
    if(fit$status==2L && look==1) return(list(status="INFEASIBLE",value=list(code="ERR_INFEASIBLE_FLOW")))
    if(fit$status!=0L) return(list(status="NOT_SOLVED",value=list(code="ERR_INTEGER_SOLVER")))
    x <- round(fit$solution);delta <- as.vector(mat%*%x)-rhs
    .p_check(all(x>=0) && all(abs(x-fit$solution)<1e-6) && all(delta[signs=="="]==0) && all(delta[signs=="<="]<=0) && all(delta[signs=='>=']>=0),"ERR_SOLUTION_CHECK")
    if(any(target!=0)) {mat <- rbind(mat,target);signs <- c(signs,"=");rhs <- c(rhs,sum(target*x))}
  }
  flow <- stats::setNames(as.list(x[seq_len(physical_n)]),ix)
  usage <- lapply(groups,function(r) list(capacity=r$capacity,used=sum(unlist(flow[paste0("d:",unlist(r$departures))]))))
  list(status="OK",value=list(flow=flow,cost=.p_txt(sum(cost*x)),shared_usage=usage))
}

.nc_transition <- function(sites,demand,lanes,w) {
  s <- .p_named(sites);links <- .p_named(lanes);assets <- .p_named(w$assets);h <- .p_day(w$horizon)
  .p_check(h>0 && length(s)>0 && length(demand)>0)
  vec <- function(v,fn=.p_day) .c_vec(v,h,scalar=!is.list(v) && length(v)==1L,parse=fn)
  default <- function(v,x) if(is.null(v)) x else v
  needs <- lapply(demand,vec);active <- caps <- ambiguous <- list()
  for(a in .p_sort(names(assets))) {
    r <- assets[[a]];caps[[a]] <- vec(r$capacity);share <- default(r$shareable,FALSE)
    .p_check(is.logical(share) && length(share)==1L && !is.na(share));active[[a]] <- vector("list",h)
    for(p in r$placements) {
      k <- .p_id(p$site);first <- .p_day(p$from_day);last <- .p_day(p$until_day)
      .p_check(k %in% names(s) && first<last && last<=h)
      for(t in seq.int(first+1,last)) active[[a]][[t]] <- union(active[[a]][[t]],k)
    }
    for(t in seq_len(h)) if(!share && length(active[[a]][[t]])>1 && caps[[a]][t]>0)
      ambiguous[[length(ambiguous)+1L]] <- list(asset=a,day=t-1L,sites=as.list(.p_sort(active[[a]][[t]])))
  }
  if(length(ambiguous)) return(list(status="UNDETERMINED",code="ERR_AMBIGUOUS_CAPACITY_LOCATION",conflicts=ambiguous))
  terms <- .nc_terms(s,h)
  base <- flex <- fc <- module <- options <- list();forced <- character()
  flag <- function(v) {.p_check(is.logical(v) && length(v)==1L && !is.na(v));v}
  for(k in .p_sort(names(s))) {
    r <- s[[k]];base[[k]] <- vec(r$capacity);flex[[k]] <- vec(default(r$flexible_capacity,0))
    .p_check(!any(flex[[k]]>0) || !is.null(r$flexible_unit_cost));fc[[k]] <- .p_dec(default(r$flexible_unit_cost,0))
    .p_dec(r$fixed_cost)
    if(flag(default(r$mandatory_open,FALSE))) forced <- c(forced,k) else options[[length(options)+1L]] <- list(site=k)
  }
  for(k in .p_sort(names(s))) {
    ms <- .p_named(default(s[[k]]$capacity_modules,list()))
    for(id in .p_sort(names(ms))) {
      m <- ms[[id]];module[[k]][[id]] <- list(cap=.p_day(m$capacity),cost=.p_dec(m$cost))
      options[[length(options)+1L]] <- list(site=k,mod=id)
    }
  }
  lc <- eligible <- list()
  for(id in names(links)) {
    r <- links[[id]];.p_check(r$site %in% names(s) && r$customer %in% names(needs))
    lc[[id]] <- vec(r$capacity);v <- default(r$eligible,TRUE)
    if(!is.list(v) && length(v)==1L) v <- rep(v,h)
    .p_check(length(v)==h);eligible[[id]] <- vapply(v,flag,TRUE)
  }
  .p_check(length(options)<=16,"ERR_ENUMERATION_LIMIT");best <- NULL
  for(mask in seq_len(2^length(options))-1L) {
    selected <- forced;bought <- list()
    for(i in seq_along(options)) if(bitwAnd(mask,bitwShiftL(1L,i-1L))) {
      q <- options[[i]]
      if(is.null(q$mod)) selected <- c(selected,q$site) else bought[[q$site]] <- c(bought[[q$site]],q$mod)
    }
    sites_chosen <- .p_sort(selected);if(!all(names(bought) %in% selected)) next
    if(!all(terms$allowed[selected])) next
    closing <- sum(terms$close[selected]);salvage <- sum(terms$value[selected])
    fixed <- sum(vapply(s[selected],function(r) .p_dec(r$fixed_cost),0))
    for(k in names(bought)) for(m in bought[[k]]) fixed <- fixed+module[[k]][[m]]$cost
    freight <- flexible <- 0;daily <- list();ok <- TRUE
    for(t in seq_len(h)) {
      arcs <- list();handles <- list()
      arc <- function(id,a,b,q,cost="0") {arcs[[length(arcs)+1L]] <<- .c_arc(id,a,b,q,cost)}
      for(k in sites_chosen) {
        cap <- base[[k]][t]+sum(vapply(module[[k]][bought[[k]]],function(r) r$cap,0))
        arc(paste0("s:",k),"ROOT",paste0("s:",k),cap)
        arc(paste0("f:",k),"ROOT",paste0("s:",k),flex[[k]][t],.p_txt(fc[[k]]))
      }
      ai <- 0L
      for(a in .p_sort(names(assets))) {
        arc(paste0("a:",a),"ROOT",paste0("a:",a),caps[[a]][t]);j <- 0L
        for(k in .p_sort(intersect(active[[a]][[t]],selected))) {
          edge <- paste("u",ai,j,sep=":");handles[[a]][[k]] <- edge
          arc(edge,paste0("a:",a),paste0("s:",k),caps[[a]][t]);j <- j+1L
        }
        ai <- ai+1L
      }
      for(id in .p_sort(names(links))) {r <- links[[id]]
        if(r$site %in% selected && eligible[[id]][t]) arc(paste0("l:",id),paste0("s:",r$site),paste0("c:",r$customer),lc[[id]][t],.p_txt(.p_dec(r$unit_cost)))
      }
      demands <- lapply(needs,"[[",t);wanted <- sum(unlist(demands));flow <- list()
      if(wanted>0) {
        names(demands) <- paste0("c:",names(demands))
        z <- network_min_cost_flow(list(ROOT=wanted),demands,arcs)
        if(z$status!="OK") {
          if(z$value$code=="ERR_INFEASIBLE_FLOW") {ok <- FALSE;break}
          return(list(status=z$status,code=z$value$code))
        }
        flow <- z$value$flow
      }
      moves <- lapply(links,function(r) .c_get(flow,paste0("l:",r$id)))
      freight <- freight+sum(vapply(names(links),function(id) moves[[id]]*.p_dec(links[[id]]$unit_cost),0))
      flexible <- flexible+sum(vapply(selected,function(k) .c_get(flow,paste0("f:",k))*fc[[k]],0))
      usage <- lapply(assets,function(r) {
        a <- r$id
        v <- stats::setNames(lapply(.p_sort(names(s)),function(k) {key <- handles[[a]][[k]];if(is.null(key)) 0 else .c_get(flow,key)}),.p_sort(names(s)))
        .p_check(sum(unlist(v))<=caps[[a]][t],"ERR_SOLUTION_CHECK");v
      })
      daily[[t]] <- list(day=t-1L,flow=moves,asset_use=usage)
    }
    if(!ok) next
    total <- fixed+freight+flexible+closing-salvage;mods <- stats::setNames(lapply(sites_chosen,function(k) as.list(.p_sort(bought[[k]]))),sites_chosen)
    tie <- unlist(lapply(.p_sort(names(bought)),function(k) paste(k,.p_sort(bought[[k]]),sep="/")),use.names=FALSE)
    if(is.null(best) || total<best$cost || (total==best$cost && (.p_path_before(sites_chosen,best$sites) ||
      (identical(sites_chosen,best$sites) && .p_path_before(tie,best$tie))))) {
      best <- list(cost=total,sites=sites_chosen,tie=tie,value=list(open_sites=as.list(sites_chosen),capacity_modules=mods,periods=daily,
        fixed_cost=.p_txt(fixed),transport_cost=.p_txt(freight),flexible_cost=.p_txt(flexible),total_cost=.p_txt(total)))
      if(terms$audit) best$value <- c(best$value,.nc_certificate(total,closing,salvage))
    }
  }
  if(is.null(best)) return(list(status="INFEASIBLE",code="ERR_FACILITY_INFEASIBLE"))
  best$value
}
