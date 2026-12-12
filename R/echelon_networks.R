# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.ech_curve <- function(values) {
  curve <- lapply(values,.tariff_decimal)
  .p_check(length(curve)>0 && !any(curve[[1L]]$d))
  if(length(curve)>1L) for(i in 2:length(curve))
    .p_check(.tariff_cmp(curve[[i]],curve[[i-1L]])>=0)
  curve
}

.ech_buffer <- function(bound,mean,exposure) {
  base <- .tariff_product(mean,.tariff_decimal(exposure))
  cap <- bound[[exposure+1L]]
  if(.tariff_cmp(cap,base)>0) .tariff_difference(cap,base) else .tariff_decimal(0)
}

.ech_assembly <- function(stages, basis, show_detail=FALSE) {
  rows <- .p_named(stages)
  .p_check(length(rows)>0 && length(basis)==1L && basis %in% c("stage","external"))
  parents <- children <- lag <- units <- options <- bound <- list()
  rate <- mu <- list()
  for (k in names(rows)) {
    r <- rows[[k]]
    .p_check(!"parent_mode" %in% names(r)||identical(r$parent_mode,"all"),"ERR_GS_ALTERNATIVE_SOURCES")
    .p_check(!("parents" %in% names(r) && !is.null(r[["parent"]])))
    edges <- if ("parents" %in% names(r)) r$parents else if (!is.null(r[["parent"]]))
      list(list(stage=r[["parent"]])) else list()
    pp <- vapply(edges,function(e) .p_id(e$stage),"")
    .p_check(!anyDuplicated(pp) && all(pp %in% names(rows)))
    parents[[k]] <- unname(pp)
    lag[[k]] <- stats::setNames(vapply(edges,function(e) .p_day(if(is.null(e$lag)) 0 else e$lag),0L),pp)
    units[[k]] <- stats::setNames(lapply(edges,function(e) .tariff_decimal(if(is.null(e$units)) 1 else e$units)),pp)
    .p_check(all(vapply(units[[k]],function(x) any(x$d!=0L),FALSE)))
    if (!length(pp)) .p_day(r$inbound_service)
    for (p in pp) children[[p]] <- c(children[[p]],k)
    .p_day(r$processing_time)
    rate[[k]] <- .tariff_decimal(r$holding_cost)
    mu[[k]] <- .tariff_decimal(r$mean_demand)
    bound[[k]] <- .ech_curve(r$demand_bound)
    choices <- sort(vapply(r$service_times,.p_day,0L))
    .p_check(length(choices)>0 && !anyDuplicated(choices))
    cap <- if (is.null(r$external_service_max)) max(choices) else .p_day(r$external_service_max)
    options[[k]] <- choices[choices<=cap]
  }
  order <- .p_topology(parents,"ERR_NETWORK_CYCLE")
  if (any(lengths(options)==0L)) return(list(status="INFEASIBLE",code="ERR_SERVICE_OPTIONS"))
  if (basis=="external") {
    .p_check(length(unique(lengths(bound)))==1L,"ERR_DEMAND_BOUND_HORIZON")
    for (k in rev(order)) for (p in parents[[k]]) {
      coeff <- units[[k]][[p]]
      mu[[p]] <- .tariff_sum(mu[[p]],.tariff_product(mu[[k]],coeff))
      bound[[p]] <- Map(function(a,b) .tariff_sum(a,.tariff_product(b,coeff)),bound[[p]],bound[[k]])
    }
  }
  roots <- .p_sort(names(rows)[lengths(parents[names(rows)])==0L])
  sinks <- .p_sort(names(rows)[lengths(children[names(rows)])==0L])
  topology <- if(any(lengths(parents)>1L)) "assembly_dag" else if(length(roots)==1L) "tree" else "forest"
  scope <- list(topology=topology,roots=as.list(roots),sinks=as.list(sinks),demand_basis=basis,capacity="uncapacitated")
  assessment <- list()
  for(k in .p_sort(names(rows))) if("capacity_per_period" %in% names(rows[[k]])) {
    capacity <- .tariff_decimal(rows[[k]]$capacity_per_period)
    cmp <- .tariff_cmp(capacity,mu[[k]])
    margin <- if(cmp>=0) .tariff_text(.tariff_difference(capacity,mu[[k]])) else
      paste0("-",.tariff_text(.tariff_difference(mu[[k]],capacity)))
    assessment[[k]] <- list(capacity_per_period=.tariff_text(capacity),mean_demand=.tariff_text(mu[[k]]),
      capacity_minus_mean=margin,mean_capacity_sufficient=cmp>=0)
  }
  if(length(assessment)) {
    shortage <- !all(vapply(assessment,"[[",FALSE,"mean_capacity_sufficient"))
    scope$capacity <- "stationary_mean_screen"
    return(list(status=if(shortage) "INFEASIBLE" else "UNDETERMINED",
      code=if(shortage) "ERR_GS_CAPACITY_SHORTFALL" else "ERR_GS_CAPACITY_NOT_CERTIFIED",
      model_scope=scope,capacity_assessment=assessment,optimal=FALSE))
  }
  inbound <- function(k,path) {
    pp <- parents[[k]]
    if (length(pp)) max(path[pp]+as.double(lag[[k]])) else rows[[k]]$inbound_service
  }
  local <- function(k,s,start) {
    tau <- max(0,start+as.double(rows[[k]]$processing_time)-s)
    .p_check(tau<length(bound[[k]]),"ERR_DEMAND_BOUND_HORIZON")
    ss <- .ech_buffer(bound[[k]],mu[[k]],tau)
    list(exposure=tau,stock=ss,cost=.tariff_product(ss,rate[[k]]))
  }
  states <- list(list(cost=.tariff_decimal(0),path=integer()))
  for (i in seq_along(order)) {
    k <- order[i]
    done <- order[seq_len(i)]
    pending <- setdiff(order,done)
    keep <- done[vapply(children[done],function(ch) any(ch %in% pending),FALSE)]
    next_states <- new.env(parent=emptyenv(),hash=TRUE)
    for (st in states) {
      start <- inbound(k,st$path)
      for (s in options[[k]]) {
        candidate <- st$path
        candidate[k] <- s
        key <- paste0("k",paste(candidate[keep],collapse=","))
        cost <- .tariff_sum(st$cost,local(k,s,start)$cost)
        prev <- next_states[[key]]
        diff <- which(candidate!=prev$path)
        cmp <- if(is.null(prev)) -1 else .tariff_cmp(cost,prev$cost)
        if (cmp<0 || (cmp==0 && length(diff) && candidate[diff[1L]]<prev$path[diff[1L]]))
          next_states[[key]] <- list(cost=cost,path=candidate)
      }
    }
    states <- as.list(next_states,all.names=TRUE)
  }
  final <- states[[1L]]
  audit <- .tariff_decimal(0)
  detail <- stats::setNames(lapply(order,function(k) {
    start <- inbound(k,final$path)
    s <- final$path[[k]]
    x <- local(k,s,start)
    audit <<- .tariff_sum(audit,x$cost)
    row <- list(service_time=s,inbound_service=start,exposure=x$exposure,safety_stock=.tariff_text(x$stock))
    if(show_detail) {
      pp <- parents[[k]]
      critical <- pp[final$path[pp]+as.double(lag[[k]])==start]
      row <- c(row,list(mean_demand=.tariff_text(mu[[k]]),mean_exposure_demand=.tariff_text(.tariff_product(mu[[k]],.tariff_decimal(x$exposure))),
        demand_bound_at_exposure=.tariff_text(bound[[k]][[x$exposure+1L]]),unit_holding_cost=.tariff_text(rate[[k]]),
        holding_cost=.tariff_text(x$cost),critical_parents=as.list(.p_sort(critical))))
    }
    row
  }),order)
  .p_check(.tariff_cmp(audit,final$cost)==0,"ERR_SOLUTION_CHECK")
  result <- list(stages=detail,holding_cost=.tariff_text(audit),optimal=TRUE)
  if(show_detail) result$model_scope <- scope
  result
}

.ech_dated <- function(opening,demand,protected,lanes,shortage_cost,dated,service_first=FALSE,pass_through=character(),dispatch_minimums=list()) {
  nodes <- .p_sort(names(opening))
  .p_check(length(nodes)>0 && !anyDuplicated(nodes) && all(nzchar(nodes)) &&
           setequal(nodes,names(demand)) && setequal(nodes,names(protected)))
  .p_check(is.list(dated) && all(names(dated) %in% c("receipts","holding_cost","terminal_minimum","terminal_value","balance_detail","comparison_policy","comparison_dispatches","minimum_served","restricted_pools")))
  for (m in dated[intersect(names(dated),c("receipts","holding_cost","terminal_minimum","terminal_value","minimum_served"))]) .p_check(length(m)==0 || (!is.null(names(m)) && all(names(m) %in% nodes)))
  policy <- dated$comparison_policy
  .p_check(is.null(policy) || identical(policy,"freight_and_shortage"))
  declared <- "comparison_dispatches" %in% names(dated)
  .p_check(is.null(policy) || !declared)
  details <- if(is.null(dated$balance_detail)) FALSE else dated$balance_detail
  .p_check(is.logical(details) && length(details)==1L && !is.na(details))
  details <- details || !is.null(policy) || declared
  horizon <- length(demand[[nodes[1L]]])
  .p_check(horizon>0)
  periods <- seq_len(horizon)
  field <- function(name,k) {v <- dated[[name]][[k]]; if(is.null(v)) 0 else v}
  opening <- .p_map(opening,.p_day)
  parse <- function(values,fn,scalar=TRUE) .c_vec(values,horizon,scalar,fn)
  req <- lapply(demand,parse,fn=.p_day,scalar=FALSE)
  protected <- lapply(protected,parse,fn=.p_day)
  at_nodes <- function(f) stats::setNames(lapply(nodes,f),nodes)
  receipts <- at_nodes(function(k) parse(field("receipts",k),.p_day))
  hold <- at_nodes(function(k) parse(field("holding_cost",k),.p_dec))
  end_min <- at_nodes(function(k) .p_day(field("terminal_minimum",k)))
  residual <- at_nodes(function(k) .p_dec(field("terminal_value",k)))
  min_served <- at_nodes(function(k) parse(field("minimum_served",k),.p_day))
  for(k in nodes) .p_check(all(min_served[[k]]<=req[[k]]),"ERR_SERVICE_BOUND")
  pools <- if(is.null(dated$restricted_pools)) list() else .p_named(dated$restricted_pools)
  pools <- pools[.p_sort(names(pools))]
  for(id in names(pools)) {
    p <- pools[[id]]
    .p_check(.p_id(p$node) %in% nodes && .ec_bool(p$local_use),"ERR_POOL_RIGHT")
    p$owner <- .p_id(p$owner)
    p$opening <- .p_day(p$opening)
    p$receipts <- parse(if(is.null(p$receipts)) 0 else p$receipts,.p_day)
    pools[[id]] <- p
  }
  for(k in nodes) {
    local <- Filter(function(p) p$node==k,pools)
    .p_check(sum(vapply(local,function(p) as.double(p$opening),0))<=opening[[k]] &&
        all(Reduce("+",lapply(local,"[[","receipts"),init=numeric(horizon))<=receipts[[k]]),"ERR_POOL_BALANCE")
  }
  penalty <- .p_dec(shortage_cost)
  total_units <- sum(unlist(opening),unlist(receipts))
  route <- list()
  rows <- .p_named(lanes)
  for (id in .p_sort(names(rows))) {
    r <- rows[[id]]
    a <- .p_id(r$from); b <- .p_id(r$to); lag <- .p_day(r$lead_time)
    .p_check(a %in% nodes && b %in% nodes && a!=b && (lag>0 || service_first))
    eligible <- vapply(r$eligible,function(f) {
      .p_check(is.logical(f) && length(f)==1 && !is.na(f));f
    },TRUE)
    if (!is.list(r$eligible) && length(eligible)==1L) eligible <- rep(eligible,horizon)
    .p_check(length(eligible)==horizon)
    capacity <- parse(r$capacity,.p_day)
    send <- .p_day(if(is.null(r$dispatch_lot)) 1 else r$dispatch_lot)
    receive <- .p_day(if(is.null(r$received_lot)) send else r$received_lot)
    .p_check(send>0 && receive<=send)
    freight <- .p_dec(r$unit_cost); fixed <- .p_dec(if(is.null(r$fixed_cost)) 0 else r$fixed_cost)
    for (t in periods) {
      cap <- min(capacity[t],total_units)%/%send
      booked <- if (is.null(dispatch_minimums[[id]])) 0 else dispatch_minimums[[id]][t]
      if (booked>0 && (!eligible[t] || booked%%send!=0 || booked>cap*send))
        return(list(status="INFEASIBLE",code="ERR_DRP_FIXED_SHIPMENT"))
      if (eligible[t] && (t+as.double(lag)<=horizon || booked>0) && cap>0)
        route[[length(route)+1L]] <- list(id=id,a=a,b=b,t=t,arrival=t+as.double(lag),cap=cap,booked=booked,send=send,
          receive=receive,freight=freight,fixed=fixed)
    }
  }

  supplied <- numeric(length(route))
  if(declared) {
    .p_check(is.list(dated$comparison_dispatches))
    for(rr in dated$comparison_dispatches) {
      id <- .p_id(rr$lane);tt <- .p_day(rr$ship_day)+1
      j <- which(vapply(route,function(r) r$id==id && r$t==tt,TRUE))
      q <- .p_day(rr$sent)
      .p_check(length(j)==1 && q>0,"ERR_COMPARISON_DISPATCH")
      .p_check(supplied[j]==0 && q%%route[[j]]$send==0 && q<=route[[j]]$cap*route[[j]]$send,"ERR_COMPARISON_DISPATCH")
      supplied[j] <- q/route[[j]]$send
    }
  }
  solve <- function(arcs,local=FALSE,prescribed=NULL) {
    idx <- matrix(seq_len(length(nodes)*horizon),nrow=length(nodes),byrow=TRUE,dimnames=list(nodes,NULL))
    missed <- idx+length(idx)
    x <- 2L*length(idx)+seq_along(arcs)
    f <- x+length(arcs)
    n <- 2L*(length(idx)+length(arcs))
    pool_stock <- matrix(n+seq_len(length(pools)*horizon),nrow=length(pools),ncol=horizon,
                         byrow=TRUE,dimnames=list(names(pools),NULL))
    pool_use <- pool_stock+length(pool_stock)
    n <- n+2L*length(pool_stock)
    cost <- upper <- numeric(n)
    balance <- matrix(0,length(idx),n); targets <- numeric(length(idx))
    rows <- list(); signs <- character(); rhs <- numeric()
    add <- function(cols,coefs,sign,b) {
      row <- numeric(n);row[cols] <- coefs
      rows[[length(rows)+1L]] <<- row; signs <<- c(signs,sign);rhs <<- c(rhs,b)
    }
    for (k in nodes) for (t in periods) {
      i <- idx[k,t]; j <- missed[k,t]
      upper[i] <- if(k %in% pass_through) 0 else total_units;upper[j] <- req[[k]][t]-min_served[[k]][t]
      cost[i] <- hold[[k]][t] - if(t==horizon) residual[[k]] else 0
      cost[j] <- penalty
      balance[i,i] <- 1;balance[i,j] <- -1
      if (t>1L) balance[i,idx[k,t-1L]] <- -1
      targets[i] <- receipts[[k]][t]-req[[k]][t]+if(t==1L) opening[[k]] else 0
      minimum <- max(protected[[k]][t],if(t==horizon) end_min[[k]] else 0)
      if (minimum>0) add(i,1,">=",minimum)
    }
    for(id in names(pools)) for(t in periods) {
      p <- pools[[id]]
      si <- pool_stock[id,t]; ui <- pool_use[id,t]
      upper[si] <- total_units
      upper[ui] <- if(p$local_use) req[[p$node]][t] else 0
      cols <- c(si,ui); coefs <- c(1,1)
      if(t>1L) {cols <- c(cols,pool_stock[id,t-1L]); coefs <- c(coefs,-1)}
      add(cols,coefs,"=",p$receipts[t]+if(t==1L) p$opening else 0)
    }
    for(k in nodes) {
      ids <- names(Filter(function(p) p$node==k,pools))
      if(length(ids)) for(t in periods) {
        add(c(pool_stock[ids,t],idx[k,t]),c(rep(1,length(ids)),-1),"<=",0)
        add(c(pool_use[ids,t],missed[k,t]),rep(1,length(ids)+1L),"<=",req[[k]][t])
      }
    }
    for (j in seq_along(arcs)) {
      r <- arcs[[j]];i <- x[j]
      upper[i] <- r$cap;cost[i] <- r$send*r$freight
      if(r$booked>0) add(i,1,">=",r$booked/r$send)
      if(!is.null(prescribed)) add(i,1,"=",prescribed[j])
      balance[idx[r$a,r$t],i] <- r$send
      if(r$arrival<=horizon) balance[idx[r$b,r$arrival],i] <- -r$receive
      if (r$fixed>0) {
        upper[f[j]] <- 1;cost[f[j]] <- r$fixed
        add(c(i,f[j]),c(1,-r$cap),"<=",0)
        add(c(i,f[j]),c(1,-1),">=",0)
      }
    }
    mat <- rbind(balance,diag(n),if(length(rows)) do.call(rbind,rows))
    signs <- c(rep("=",length(idx)),rep("<=",n),signs)
    rhs <- c(targets,upper,rhs)
    objective <- cost
    if(local) objective[as.vector(idx)] <- 0
    common <- Reduce(.p_gcd,abs(objective),init=0)
    primary <- if(common>0) objective/common else objective
    .p_check(sum(abs(primary)*upper)<2^43,"ERR_SOLVER_SCALE")
    choices <- c(as.vector(t(missed)),x,as.vector(t(pool_stock)))
    goals <- list(primary)
    if(service_first) {
      goal <- numeric(n);goal[as.vector(missed)] <- 1
      goals <- c(list(goal),goals)
    }
    # Mixed radix within bounded blocks limits calls for large calendars.
    w <- numeric(n);radix <- 1
    flush <- function(ids) {
      weight <- 1;g <- numeric(n)
      for (i in rev(ids)) {g[i] <- weight;weight <- weight*(1+upper[i])}
      g
    }
    block <- integer()
    for (i in choices[upper[choices]>0]) {
      if (length(block) && radix*(1+upper[i])>1e7) {
        goals[[length(goals)+1L]] <- flush(block);block <- integer();radix <- 1
      }
      block <- c(block,i);radix <- radix*(1+upper[i])
    }
    if(length(block)) goals[[length(goals)+1L]] <- flush(block)
    for (j in seq_along(goals)) {
      goal <- goals[[j]]
      fit <- lpSolve::lp("min",goal,mat,signs,rhs,all.int=TRUE,scale=0)
      if (fit$status==2L && j==1L) return(list(status="INFEASIBLE",code="ERR_REBALANCE_INFEASIBLE"))
      if (fit$status!=0L) return(list(status="NOT_SOLVED",code="ERR_INTEGER_SOLVER"))
      plan <- round(fit$solution)
      check <- as.vector(mat %*% plan)-rhs
      .p_check(all(abs(plan-fit$solution)<1e-6) && all(plan>=0) &&
               all(check[signs=="="]==0) && all(check[signs=="<="]<=0) && all(check[signs==">="]>=0),
               "ERR_SOLUTION_CHECK")
      if(any(goal!=0)) {
        mat <- rbind(mat,goal);signs <- c(signs,"=");rhs <- c(rhs,sum(goal*plan))
      }
    }
    trips <- list();sent <- arrived <- matrix(0,length(nodes),horizon,dimnames=list(nodes,NULL))
    freight <- holding <- shortage <- credit <- 0
    for (j in seq_along(arcs)) if(plan[x[j]]>0) {
      r <- arcs[[j]]
      out <- plan[x[j]]*r$send;into <- plan[x[j]]*r$receive
      sent[r$a,r$t] <- sent[r$a,r$t]+out
      if(r$arrival<=horizon) arrived[r$b,r$arrival] <- arrived[r$b,r$arrival]+into
      freight <- freight+out*r$freight+r$fixed
      trips[[length(trips)+1L]] <- list(lane=r$id,ship_day=r$t-1L,arrival_day=r$arrival-1L,
        sent=out,received=into,lost=out-into)
    }
    ledger <- unmet <- ending <- list()
    for (k in nodes) {
      stock <- opening[[k]]
      unmet[[k]] <- as.list(plan[missed[k,]])
      for (t in periods) {
        short <- plan[missed[k,t]];served <- req[[k]][t]-short
        end <- stock+receipts[[k]][t]+arrived[k,t]-sent[k,t]-served
        .p_check(end==plan[idx[k,t]] && end>=protected[[k]][t] && served>=min_served[[k]][t],"ERR_SOLUTION_CHECK")
        ledger[[k]][[t]] <- list(day=t-1L,opening=stock,receipts=receipts[[k]][t],arrivals=arrived[k,t],
          departures=sent[k,t],served=served,unmet=short,ending=end)
        holding <- holding+end*hold[[k]][t];shortage <- shortage+short*penalty;stock <- end
      }
      .p_check(stock>=end_min[[k]],"ERR_SOLUTION_CHECK")
      ending[[k]] <- stock;credit <- credit+stock*residual[[k]]
    }
    final <- .p_limit(freight+shortage+holding-credit)
    .p_check(final==sum(plan*cost),"ERR_SOLUTION_CHECK")
    outcome <- list(transfers=trips,unmet=unmet,ending_stock=ending,ledger=ledger,transfer_cost=.p_txt(freight),
         shortage_cost=.p_txt(shortage),holding_cost=.p_txt(holding),terminal_credit=.p_txt(credit),
         total_cost=.p_txt(final),optimal=TRUE)
    if(length(pools)) {
      for(id in names(pools)) {
        p <- pools[[id]]
        on <- p$opening
        history <- list()
        for(t in periods) {
          served <- plan[pool_use[id,t]]
          end <- plan[pool_stock[id,t]]
          .p_check(on+p$receipts[t]-served==end && (served==0 || p$local_use),"ERR_SOLUTION_CHECK")
          history[[t]] <- list(day=t-1L,opening=on,receipts=p$receipts[t],served=served,ending=end)
          on <- end
        }
        outcome$restricted_pools[[id]] <- list(node=p$node,owner=p$owner,ledger=history)
      }
    }
    if(details) {
      lost <- numeric(horizon);in_transit <- 0;net <- vector("list",horizon)
      for(tr in trips) lost[tr$arrival_day+1] <- lost[tr$arrival_day+1]+tr$lost
      for(t in periods) {
        field_sum <- function(key) sum(vapply(ledger,function(v) v[[t]][[key]],0))
        start <- field_sum("opening");rec <- field_sum("receipts");out <- field_sum("departures")
        into <- field_sum("arrivals");served <- field_sum("served");end <- field_sum("ending")
        tr0 <- in_transit;in_transit <- tr0+out-into-lost[t]
        .p_check(in_transit>=0 && start+tr0+rec==end+in_transit+served+lost[t],"ERR_SOLUTION_CHECK")
        net[[t]] <- list(day=t-1L,opening_on_hand=start,opening_transit=tr0,receipts=rec,
                         dispatched=out,arrivals=into,transit_loss=lost[t],served=served,ending_on_hand=end,ending_transit=in_transit)
      }
      .p_check(in_transit==0,"ERR_SOLUTION_CHECK")
      outcome$network_ledger <- net
    }
    outcome
  }
  plan <- solve(route)
  if (!is.null(plan$status) || service_first) return(plan)
  baseline <- if(length(route)) solve(list()) else plan
  feasible <- is.null(baseline$status)
  if (!feasible && baseline$status!="INFEASIBLE") return(baseline)
  ans <- c(plan,list(without_transfer_status=if(feasible) "OK" else "INFEASIBLE",
              without_transfer_cost=baseline$total_cost,savings=if(feasible)
                .p_txt(.p_dec(baseline$total_cost,FALSE)-.p_dec(plan$total_cost,FALSE)) else NULL))
  if(!is.null(policy) || declared) {
    other <- solve(route,local=!is.null(policy),prescribed=if(declared) supplied else NULL)
    state <- if(is.null(other$status)) "OK" else other$status
    cmp <- list(policy=if(declared) "declared_dispatches" else policy,status=state)
    if(state=="OK") {
      other$optimal <- NULL
      cmp <- c(cmp,other)
      cmp$freight_and_shortage_cost <- .p_txt(.p_dec(other$transfer_cost)+.p_dec(other$shortage_cost))
      cmp$network_savings <- .p_txt(.p_dec(other$total_cost,FALSE)-.p_dec(plan$total_cost,FALSE))
    } else cmp$code <- other$code
    ans$comparison <- cmp
  }
  ans
}
