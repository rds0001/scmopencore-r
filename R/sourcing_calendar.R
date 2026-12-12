# Common future orders are evaluated against a finite collection of joint supply paths.
.src_default <- function(x, value) if (is.null(x)) value else x
.src_vector <- function(x,h,parse) {
  # JSON arrays are lists, including one-element calendars. Atomic scalars repeat.
  if (!is.list(x) && length(x)==1L) x <- rep(as.list(x),h)
  .p_check(length(x)==h,"ERR_SOURCING_CALENDAR")
  lapply(x,parse)
}
.src_days <- function(x,h) unlist(.src_vector(x,h,.p_day),use.names=FALSE)
.src_qual <- function(x) {
  .p_check(is.null(x)||.ec_bool(x),"ERR_QUALIFICATION")
  if(is.null(x)) NA else x
}
.src_quotes <- function(r,h,known) {
  base <- .q_nonnegative(.src_default(r$fixed_cost,0))
  source <- if("quotes" %in% names(r)) r$quotes else
    list(list(id=r$id,qualified=TRUE,tiers=list(list(from_qty=1,unit_cost=r$unit_cost))))
  out <- list()
  visible <- Filter(function(q) .p_day(.src_default(q$known_day,0))<=known,source)
  for(q in .ec_named(visible)) {
    first <- .p_day(.src_default(q$valid_from,0))
    end <- .p_day(.src_default(q$valid_to,h))
    .p_check(first<end,"ERR_QUOTE_WINDOW")
    permitted <- .src_qual(q$qualified)
    kw <- .p_day(.src_default(q$known_day,0))
    method <- .src_default(q$pricing,"all_units")
    .p_check(method %in% c("all_units","incremental"),"ERR_PRICE_TIERS")
    b <- vapply(q$tiers,function(x) .p_day(x$from_qty),0L)
    idx <- order(b)
    .p_check(length(b)>0L && min(b)==1L && !anyDuplicated(b),"ERR_PRICE_TIERS")
    tiers <- q$tiers[idx]
    b <- b[idx]
    fixed <- if(is.null(q$fixed_cost)) base else .q_nonnegative(q$fixed_cost)
    prior <- .q(0)
    segments <- list()
    for(j in seq_along(b)) {
      price <- .q_nonnegative(tiers[[j]]$unit_cost)
      hi <- if(j==length(b)) Inf else b[j+1L]-1
      offset <- if(method=="incremental") .q_plus(prior,.q_mul(.q(b[j]-1),price),-1) else .q(0)
      segments[[j]] <- list(lo=b[j],hi=hi,unit=price,fixed=.q_plus(fixed,offset))
      if(is.finite(hi)) prior <- .q_plus(prior,.q_mul(.q(hi-b[j]+1),price))
    }
    out[[q$id]] <- list(first=max(first,kw),end=end,qual=permitted,segments=segments,id=q$id)
  }
  out
}
.src_prepare <- function(p) {
  items <- .p_sort(names(p$requirements))
  .p_check(length(items)>0 && !anyDuplicated(items) && all(nzchar(items)))
  h <- length(p$requirements[[items[1L]]])
  .p_check(h>0L && all(lengths(p$requirements)==h),"ERR_SOURCING_CALENDAR")
  demand <- lapply(p$requirements[items],function(x) .src_days(x,h))
  .p_check(setequal(names(p$opening),items))
  opening <- vapply(p$opening[items],.p_day,0L)
  rate <- function(x) {
    if(is.null(x)) return(stats::setNames(rep(list(.q(0)),length(items)),items))
    .p_check(setequal(names(x),items))
    lapply(x[items],.q_nonnegative)
  }
  service <- .src_default(p$service,"hard")
  .p_check(service %in% c("hard","penalized"))
  known <- .p_day(.src_default(p$known_at,0))
  flag <- function(x) { .p_check(.ec_bool(x),"ERR_SOURCING_CALENDAR");x }
  lanes <- lapply(.ec_named(p$lanes),function(r) {
    .p_check(r$item %in% items && .p_day(r$multiple)>0L)
    list(id=r$id,item=r$item,qual=.src_qual(r$qualified),lead=.src_days(r$lead_time,h),cap=.src_days(r$capacity,h),
         order=unlist(.src_vector(.src_default(r$order_calendar,TRUE),h,flag)),
         receive=unlist(.src_vector(.src_default(r$receipt_calendar,TRUE),h,flag)),
         moq=.p_day(r$minimum_order),lot=r$multiple,group=if(!is.null(r$dependency_group)) .p_id(r$dependency_group),
         floor=.p_day(.src_default(r$contract_minimum,0)),quotes=.src_quotes(r,h,known))
  })
  ids <- names(lanes)
  raw <- if("scenarios" %in% names(p)) p$scenarios else
    list(list(id="base",weight=1,delivered_fraction=stats::setNames(rep(list(1),length(ids)),ids)))
  states <- lapply(.ec_named(raw),function(s) {
    .p_check(setequal(names(s$delivered_fraction),ids) && all(names(s$extra_lead) %in% ids),"ERR_SCENARIO_COVERAGE")
    y <- lapply(s$delivered_fraction[ids],function(x) {
      f <- .src_vector(x,h,.q_nonnegative)
      .p_check(all(vapply(f,function(z) .q_cmp(z,.q(1))<=0,FALSE)))
      f
    })
    arrival <- lapply(lanes,function(r) {
      d <- (seq_len(h)-1)+r$lead+.src_days(.src_default(s$extra_lead[[r$id]],0),h)
      vapply(d,function(t) {while(t<h && !r$receive[t+1L]) t <- t+1; t},0.0)
    })
    list(weight=.q_nonnegative(s$weight),yield=y,dates=arrival)
  })
  .p_check(.q_cmp(Reduce(.q_plus,lapply(states,"[[","weight"),init=.q(0)),.q(1))==0,"ERR_PROBABILITIES")
  contracts <- lapply(.ec_named(.src_default(p$contracts,list())),function(x) {
    keys <- unlist(x$lanes,use.names=FALSE)
    .p_check(length(keys)>0L && !anyDuplicated(keys) && all(keys %in% ids),"ERR_SOURCING_CONTRACT")
    lo <- .p_day(.src_default(x$minimum_qty,0))
    hi <- if(is.null(x$maximum_qty)) Inf else .p_day(x$maximum_qty)
    .p_check(lo<=hi,"ERR_SOURCING_CONTRACT")
    share <- NULL
    if(any(c("minimum_share","maximum_share","share_lanes") %in% names(x))) {
      base <- unlist(.src_default(x$share_lanes,ids),use.names=FALSE)
      lower <- .q_nonnegative(.src_default(x$minimum_share,0))
      upper <- .q_nonnegative(.src_default(x$maximum_share,1))
      .p_check(!anyDuplicated(base) && all(keys %in% base) && all(base %in% ids) &&
               .q_cmp(lower,upper)<=0 && .q_cmp(upper,.q(1))<=0,"ERR_SOURCING_CONTRACT")
      share <- list(base=base,minimum=lower,maximum=upper)
    }
    list(ids=keys,lo=lo,hi=hi,cap=if(!is.null(x$capacity)) .src_days(x$capacity,h),share=share)
  })
  list(h=h,items=items,demand=demand,opening=opening,holding=rate(p$holding_cost),loss=rate(p$shortage_cost),
    maximum=if(!is.null(p$max_scenario_shortage)) .q_nonnegative(p$max_scenario_shortage),
    service=service,lanes=lanes,states=states,contracts=contracts)
}

.src_solve <- function(w,pending=FALSE) {
  objective <- bounds <- rows <- list()
  choices <- quote_ties <- numeric()
  keys <- names(w$lanes)
  days <- seq_len(w$h)
  qcols <- matrix(0L,length(keys),w$h,dimnames=list(keys,NULL))
  options <- list()
  var <- function(upper,cost=.q(0)) {
    j <- length(bounds)+1L
    bounds[[j]] <<- upper
    objective[[j]] <<- cost
    j
  }
  constrain <- function(idx,coef,lo,hi) {
    rows[[length(rows)+1L]] <<- list(ids=idx,coef=coef,lo=lo,hi=hi)
  }
  for(k in keys) {
    r <- w$lanes[[k]]
    for(t in days) {
      cap <- r$cap[t]
      q <- var(cap)
      qcols[k,t] <- q
      choices <- c(choices,q)
      idx <- q
      coef <- -1
      picks <- integer()
      for(offer in r$quotes) {
        permissions <- c(r$qual,offer$qual)
        if(!r$order[t] || t-1L<offer$first || t-1L>=offer$end || any(permissions %in% FALSE) ||
           (!pending && anyNA(permissions))) next
        for(segment in offer$segments) {
          low <- ceiling(max(1,r$moq,segment$lo)/r$lot)
          high <- floor(min(cap,segment$hi)/r$lot)
          if(high<low) next
          pick <- var(1,segment$fixed)
          packs <- var(high,.q_mul(.q(r$lot),segment$unit))
          constrain(c(packs,pick),c(1,-low),0,Inf)
          constrain(c(packs,pick),c(1,-high),-Inf,0)
          idx <- c(idx,packs);coef <- c(coef,r$lot);picks <- c(picks,pick)
          options[[length(options)+1L]] <- list(k=k,t=t,quote=offer$id,pick=pick,packs=packs,unit=segment$unit,fixed=segment$fixed)
        }
      }
      constrain(idx,coef,0,0)
      if(length(picks)) constrain(picks,rep(1,length(picks)),0,1)
      quote_ties <- c(quote_ties,rev(picks))
    }
    if(r$floor) constrain(qcols[k,],rep(1,w$h),r$floor,Inf)
  }
  for(contract in w$contracts) {
    ids <- contract$ids
    cols <- as.vector(qcols[ids,,drop=FALSE])
    constrain(cols,rep(1,length(cols)),contract$lo,contract$hi)
    if(!is.null(contract$share)) {
      base <- contract$share$base
      for(bound in c("minimum","maximum")) {
        fraction <- contract$share[[bound]]
        coeff <- fraction[2L]*(base %in% ids)-fraction[1L]
        constrain(as.vector(qcols[base,,drop=FALSE]),rep(coeff,w$h),
                  if(bound=="minimum") 0 else -Inf,if(bound=="maximum") 0 else Inf)
      }
    }
    if(!is.null(contract$cap)) for(t in days)
      constrain(qcols[ids,t],rep(1,length(ids)),0,contract$cap[t])
  }
  lcm <- function(a,b) .p_limit(a/.p_gcd(a,b)*b)
  for(s in w$states) {
    short_cols <- short_scales <- numeric()
    for(i in w$items) {
      ids <- keys[vapply(w$lanes,function(r) r$item==i,FALSE)]
      scales <- unlist(lapply(s$yield[ids],function(v) vapply(v,"[[",0.0,2L)),use.names=FALSE)
      scale <- Reduce(lcm,scales,init=1)
      upper <- w$opening[[i]]*scale
      arrival_ids <- arrival_units <- vector("list",w$h)
      max_receipts <- numeric(w$h)
      for(k in ids) for(u in days) {
        t <- s$dates[[k]][u]+1L
        if(t>w$h) next
        amount <- s$yield[[k]][[u]]
        units <- amount[1L]*(scale/amount[2L])
        arrival_ids[[t]] <- c(arrival_ids[[t]],qcols[k,u])
        arrival_units[[t]] <- c(arrival_units[[t]],units)
        max_receipts[t] <- max_receipts[t]+units*w$lanes[[k]]$cap[u]
      }
      prev <- NULL
      hold <- .q_div(.q_mul(s$weight,w$holding[[i]]),.q(scale))
      loss <- .q_div(.q_mul(s$weight,w$loss[[i]]),.q(scale))
      for(t in days) {
        due <- w$demand[[i]][t]*scale
        upper <- max(0,upper+max_receipts[t]-due)
        ending <- var(upper,hold)
        shortage <- var(if(w$service=="hard") 0 else due,loss)
        idx <- c(ending,shortage,prev)
        coef <- c(1,-1,if(length(prev)) -1)
        idx <- c(idx,arrival_ids[[t]])
        if(length(arrival_units[[t]])) coef <- c(coef,-arrival_units[[t]])
        rhs <- (if(t==1L) w$opening[[i]]*scale else 0)-due
        constrain(idx,coef,rhs,rhs)
        if(w$service=="penalized" && upper>0 && due>0) {
          deficit <- var(1)
          constrain(c(ending,deficit),c(1,upper),-Inf,upper)
          constrain(c(shortage,deficit),c(1,-due),-Inf,0)
        }
        short_cols <- c(short_cols,shortage)
        short_scales <- c(short_scales,scale)
        prev <- ending
      }
    }
    if(!is.null(w$maximum)) {
      scale <- Reduce(lcm,short_scales,init=w$maximum[2L])
      constrain(short_cols,scale/short_scales,0,w$maximum[1L]*(scale/w$maximum[2L]))
    }
  }
  ub <- unlist(bounds,use.names=FALSE)
  for(j in seq_along(ub)) constrain(j,1,-Inf,ub[j])
  matrix <- matrix(0,2L*length(rows),length(ub))
  directions <- character(nrow(matrix))
  rhs <- numeric(nrow(matrix))
  count <- 0L
  for(r in rows) {
    signs <- if(r$lo==r$hi) "=" else c(if(is.finite(r$lo)) ">=",if(is.finite(r$hi)) "<=")
    for(sign in signs) {
      count <- count+1L
      matrix[count,r$ids] <- r$coef
      directions[count] <- sign
      rhs[count] <- if(sign=="<=") r$hi else r$lo
    }
  }
  use <- seq_len(count)
  matrix <- matrix[use,,drop=FALSE]
  directions <- directions[use];rhs <- rhs[use]
  denom <- Reduce(lcm,vapply(objective,"[[",0.0,2L),init=1)
  coefs <- vapply(objective,function(v) .p_limit(v[1L]*(denom/v[2L])),0.0)
  .p_check(max(abs(c(matrix,rhs,ub)))<2^43 && sum(abs(coefs)*ub)<2^43,"ERR_SOLVER_SCALE")
  ans <- .c_lex_milp(coefs,matrix,directions,rhs,integer(),seq_along(ub),
                     c(choices,quote_ties),"ERR_SOURCING_INFEASIBLE")
  if(!is.null(ans$status)) return(ans)
  x <- ans$solution
  lhs <- as.vector(matrix %*% x)
  .p_check(all(x>=0 & x<=ub) && all(lhs[directions=="="]==rhs[directions=="="]) &&
    all(lhs[directions=="<="]<=rhs[directions=="<="]) && all(lhs[directions==">="]>=rhs[directions==">="]),"ERR_SOLUTION_CHECK")
  orders <- lapply(keys,function(k) as.list(x[qcols[k,]]));names(orders) <- keys
  purchases <- list();spend <- .q(0)
  for(o in options) if(x[o$pick]>0L) {
    r <- w$lanes[[o$k]];n <- x[o$packs]*r$lot
    charge <- .q_plus(.q_mul(.q(n),o$unit),o$fixed)
    purchases[[length(purchases)+1L]] <- list(lane=o$k,item=r$item,order_day=o$t-1L,quantity=n,quote=o$quote,cost=.q_text(charge),
      arrival_days=lapply(w$states,function(s) s$dates[[o$k]][o$t]),
      delivered_qty=lapply(w$states,function(s) .q_text(.q_mul(.q(n),s$yield[[o$k]][[o$t]]))))
    spend <- .q_plus(spend,charge)
  }
  result <- .src_replay(w,orders,purchases,spend)
  .p_check(.q_cmp(.q(result$total_cost),.q_reduce(ans$objective,denom))==0,"ERR_SOLUTION_CHECK")
  result
}

.src_replay <- function(w,orders,purchases,spend) {
  days <- seq_len(w$h)
  expected_hold <- expected_loss <- expected_short <- .q(0)
  cases <- shortages <- list()
  for(name in names(w$states)) {
    s <- w$states[[name]]
    hold <- lost <- shortage <- .q(0)
    amounts <- list()
    for(i in w$items) {
      receipts <- rep(list(.q(0)),w$h);transit <- .q(0)
      for(k in names(orders)) if(w$lanes[[k]]$item==i) for(t in days) {
        when <- s$dates[[k]][t]
        amount <- .q_mul(.q(orders[[k]][[t]]),s$yield[[k]][[t]])
        if(when<w$h) receipts[[when+1L]] <- .q_plus(receipts[[when+1L]],amount)
        else transit <- .q_plus(transit,amount)
      }
      stock <- .q(w$opening[[i]])
      ends <- served <- gaps <- list()
      for(t in days) {
        d <- .q(w$demand[[i]][t])
        stock <- .q_plus(stock,receipts[[t]])
        fill <- if(.q_cmp(stock,d)<0) stock else d
        stock <- .q_plus(stock,fill,-1)
        gap <- .q_plus(d,fill,-1)
        ends[[t]] <- .q_text(stock);served[[t]] <- .q_text(fill);gaps[[t]] <- .q_text(gap)
        hold <- .q_plus(hold,.q_mul(stock,w$holding[[i]]))
        lost <- .q_plus(lost,.q_mul(gap,w$loss[[i]]))
        shortage <- .q_plus(shortage,gap)
      }
      amounts[[i]] <- list(receipts=lapply(receipts,.q_text),closing_stock=ends,served=served,shortages=gaps,terminal_transit=.q_text(transit))
    }
    .p_check((w$service!="hard" || shortage[1L]==0) && (is.null(w$maximum)||.q_cmp(shortage,w$maximum)<=0),"ERR_SOLUTION_CHECK")
    cases[[name]] <- list(weight=.q_text(s$weight),items=amounts,shortage=.q_text(shortage),holding_cost=.q_text(hold),shortage_cost=.q_text(lost))
    shortages[[name]] <- .q_text(shortage)
    expected_hold <- .q_plus(expected_hold,.q_mul(s$weight,hold))
    expected_loss <- .q_plus(expected_loss,.q_mul(s$weight,lost))
    expected_short <- .q_plus(expected_short,.q_mul(s$weight,shortage))
  }
  short <- lapply(shortages,.q)
  worst <- Reduce(function(a,b) if(.q_cmp(a,b)>0) a else b,short,init=.q(0))
  complete <- names(short)[vapply(short,function(z) z[1L]==0,FALSE)]
  probability <- Reduce(.q_plus,lapply(w$states[complete],"[[","weight"),init=.q(0))
  list(risk_status=if(worst[1L]==0) "FULL_SERVICE_ALL_SCENARIOS" else "SHORTAGE_IN_SCENARIOS",
       worst_scenario_shortage=.q_text(worst),full_service_probability=.q_text(probability),
       orders=orders,purchases=purchases,purchase_cost=.q_text(spend),expected_holding_cost=.q_text(expected_hold),
       expected_shortage_cost=.q_text(expected_loss),expected_shortage=.q_text(expected_short),
       total_cost=.q_text(.q_plus(.q_plus(spend,expected_hold),expected_loss)),scenario_shortages=shortages,scenarios=cases,
       dependency_groups=lapply(w$lanes,"[[","group"))
}
.src_calendar <- function(p) {
  currency <- if("currency" %in% names(p)) .p_id(p$currency)
  w <- .src_prepare(p)
  result <- .src_solve(w)
  unresolved <- names(w$lanes)[vapply(w$lanes,function(r) is.na(r$qual) ||
       any(vapply(r$quotes,function(q) is.na(q$qual),FALSE)),FALSE)]
  if(identical(result$status,"INFEASIBLE") && length(unresolved)>0L) {
    possible <- .src_solve(w,TRUE)
    if(is.null(possible$status)) return(list(status="UNDETERMINED",code="ERR_SOURCING_QUALIFICATION",unresolved_lanes=as.list(unresolved)))
    if(possible$status!="INFEASIBLE") return(possible)
  }
  if(!is.null(currency)) result$currency <- currency
  if(length(unresolved)) result$unresolved_lanes <- as.list(unresolved)
  result
}
