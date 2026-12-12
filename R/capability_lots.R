# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.c_lot_model <- function(demand,capacity,setup_cost,unit_cost,holding_cost,initial_stock,terminal_stock,
                           lot_multiple,minimum_lot,unit_load,setup_load,available_qty,fixed_production,
                           setup_families=NULL,family_setup_cost=0,family_setup_load=0L,
                           component_requirements=NULL,material_receipts=NULL,bound_details=FALSE,outsourcing=NULL,overtime=NULL,backlog=NULL) {
  items <- .p_sort(names(demand))
  .p_check(length(items)>0L && !anyDuplicated(items))
  .p_check(!is.null(capacity),"ERR_UNPROVEN_LOT_BOUND")
  periods <- length(capacity)
  .p_check(periods>0L)
  item_field <- function(x,id,default=NULL) {
    if (is.null(x)) return(default)
    if (!is.null(names(x))) {
      .p_check(setequal(names(x),items),"ERR_LOT_ITEMS")
      if (is.null(x[[id]])) default else x[[id]]
    } else x
  }
  daily <- function(x,parse,default=NULL) {
    vapply(items,function(id) .c_vec(item_field(x,id,default),periods,TRUE,parse),numeric(periods))
  }
  table <- function(x,parse,default=NULL) matrix(daily(x,parse,default),nrow=periods,ncol=length(items),dimnames=list(NULL,items))
  gross <- table(demand,.p_day)
  valid_keys <- function(x) !length(x) || (!is.null(names(x)) && !anyDuplicated(names(x)) &&
                                            all(names(x) %in% items))
  .p_check(valid_keys(component_requirements) && valid_keys(material_receipts),"ERR_LOT_MATERIALS")
  bill <- matrix(0,length(items),length(items),dimnames=list(items,items))
  for (parent in names(component_requirements)) {
    use <- component_requirements[[parent]]
    .p_check(valid_keys(use),"ERR_LOT_MATERIALS")
    for (child in names(use)) {
      coefficient <- .p_day(use[[child]])
      .p_check(coefficient>0,"ERR_LOT_MATERIALS")
      bill[child,parent] <- coefficient
    }
  }
  .p_topology(stats::setNames(lapply(items,function(k) items[bill[,k]>0]),items),"ERR_BOM_CYCLE")
  receipts <- matrix(0,periods,length(items),dimnames=list(NULL,items))
  for (k in names(material_receipts)) receipts[,k] <- .c_vec(material_receipts[[k]],periods,TRUE,.p_day)
  lot <- table(lot_multiple,.p_day,1L)
  minimum <- table(minimum_lot,.p_day,0L)
  run_load <- table(unit_load,.p_day,1L)
  activation <- table(setup_load,.p_day,0L)
  setup <- table(setup_cost,.p_dec)
  cost <- table(unit_cost,.p_dec)
  hold <- table(holding_cost,.p_dec)
  .p_check(!is.null(capacity) && !any(vapply(capacity,is.null,TRUE)),"ERR_UNPROVEN_LOT_BOUND")
  supply <- .c_vec(capacity,periods,TRUE,.p_day)
  flex <- !is.null(outsourcing)||!is.null(overtime)||!is.null(backlog)
  regular <- supply
  check_policy <- function(x,required,allowed=required) {
    if(!is.null(x))
      .p_check(is.list(x) && all(required %in% names(x)) && !anyDuplicated(names(x)) &&
               all(names(x) %in% allowed),"ERR_LOT_POLICY")
  }
  check_policy(outsourcing,c("capacity","unit_cost"),c("capacity","unit_cost","lead_time"))
  check_policy(overtime,c("capacity","unit_cost"))
  check_policy(backlog,c("limit","unit_cost"))
  if(flex) {
    buy_cap <- table(outsourcing$capacity,.p_day,0)
    buy_price <- table(outsourcing$unit_cost,.p_dec,0)
    lead <- table(outsourcing$lead_time,.p_day,0)
    late_cap <- table(backlog$limit,.p_day,0)
    late_price <- table(backlog$unit_cost,.p_dec,0)
    extra_cap <- .c_vec(if(is.null(overtime)) 0 else overtime$capacity,periods,TRUE,.p_day)
    extra_price <- .c_vec(if(is.null(overtime)) 0 else overtime$unit_cost,periods,TRUE,.p_dec)
    supply <- .p_limit(regular+as.numeric(extra_cap))
    for(j in seq_along(items)) {
      buy_cap[seq_len(periods)+as.numeric(lead[,j])>periods,j] <- 0
      late_cap[,j] <- pmin(late_cap[,j],cumsum(gross[,j]))
    }
    late_cap[periods,] <- 0
  }
  start <- vapply(items,function(id) .p_day(item_field(initial_stock,id,0L)),0L)
  target <- vapply(items,function(id) .p_day(item_field(terminal_stock,id,0L)),0L)
  .p_check(all(lot>0L) && all(run_load>0L),"ERR_LOT_RATE")
  cap_units <- matrix(pmax(0,matrix(rep(supply,length(items)),nrow=periods)-activation),nrow=periods)%/%run_load
  total_units <- vapply(seq_along(items),function(j) if(any(bill[j,]!=0)) sum(cap_units[,j]) else sum(gross[,j])+target[j]-start[j]-sum(receipts[,j]),0)
  upper <- cap_units
  availability_limits <- matrix(NA_real_,periods,length(items))
  fixed <- matrix(NA_real_,nrow=periods,ncol=length(items))
  for (j in seq_along(items)) {
    available <- item_field(available_qty,items[j])
    commitment <- item_field(fixed_production,items[j])
    if (!is.null(available)) {
      availability_limits[,j] <- .c_vec(available,periods,TRUE,.p_day)
      upper[,j] <- pmin(upper[,j],availability_limits[,j])
    }
    upper[,j] <- (pmin(upper[,j],max(0,total_units[j]))%/%lot[,j])*lot[,j]
    if (!is.null(commitment)) {
      if(length(commitment)==1L) commitment <- rep(commitment,periods)
      .p_check(length(commitment)==periods)
      fixed[,j] <- vapply(commitment,function(v) if(is.null(v)) NA_real_ else .p_day(v),0)
    }
  }
  # q indexes lot counts, y start-ups and i ending stock.
  index <- matrix(seq_along(gross),nrow=periods)
  size <- length(index)
  if (is.null(setup_families)) {
    .p_check(length(family_setup_cost)==1L && length(family_setup_load)==1L &&
               .p_dec(family_setup_cost)==0 && .p_day(family_setup_load)==0,"ERR_SETUP_FAMILY")
  } else {
    .p_check(!length(setup_families) || (!is.null(names(setup_families)) &&
               !anyDuplicated(names(setup_families)) && all(names(setup_families) %in% items)),
             "ERR_SETUP_FAMILY")
  }
  family_for <- vapply(setup_families,.p_id,"")
  families <- .p_sort(unique(unname(family_for)))
  family_table <- function(setting,parse) {
    if (!is.null(names(setting))) .p_check(setequal(names(setting),families),"ERR_SETUP_FAMILY")
    out <- matrix(0,periods,length(families),dimnames=list(NULL,families))
    for (f in families) {
      field <- if (is.null(names(setting))) setting else setting[[f]]
      out[,f] <- .c_vec(field,periods,TRUE,parse)
    }
    out
  }
  family_cost <- family_table(family_setup_cost,.p_dec)
  family_load <- family_table(family_setup_load,.p_day)
  family_index <- matrix(3L*size+seq_along(family_cost),periods,length(families),
                         dimnames=list(NULL,families))
  cols <- 3L*size+length(family_cost)
  if(flex) {
    buy_index <- cols+index
    late_index <- cols+size+index
    sign_index <- cols+2L*size+index
    extra_index <- cols+3L*size+seq_len(periods)
    cols <- cols+3L*size+periods
  }
  row <- numeric(cols)
  rows <- list()
  dir <- character()
  rhs <- numeric()
  add <- function(r,sign,bound) {
    rows[[length(rows)+1L]] <<- r
    dir <<- c(dir,sign)
    rhs <<- c(rhs,bound)
  }
  for (j in seq_along(items)) for (t in seq_len(periods)) {
    k <- index[t,j]
    balance <- row
    balance[k] <- lot[t,j]
    balance[2L*size+k] <- -1
    if (t>1L) balance[2L*size+index[t-1L,j]] <- 1
    material <- row
    material[index[t,]] <- bill[j,]*lot[t,]
    balance <- balance-material
    if(flex) {
      delivered <- which(seq_len(periods)+as.numeric(lead[,j])==t)
      balance[buy_index[delivered,j]] <- 1
      material[buy_index[delivered,j]] <- -1
      balance[late_index[t,j]] <- 1
      if(t>1L) balance[late_index[t-1L,j]] <- -1
      buy_bound <- late_bound <- inventory_bound <- row
      buy_bound[buy_index[t,j]] <- 1
      add(buy_bound,"<=",buy_cap[t,j])
      max_stock <- if(any(bill[j,]!=0)) start[j]+sum(receipts[seq_len(t),j]+cap_units[seq_len(t),j]+buy_cap[seq_len(t),j]) else sum(gross[,j])-sum(gross[seq_len(t),j])+target[j]
      inventory_bound[2L*size+k] <- 1
      inventory_bound[sign_index[t,j]] <- -max_stock
      add(inventory_bound,"<=",0)
      late_bound[late_index[t,j]] <- 1
      late_bound[sign_index[t,j]] <- late_cap[t,j]
      add(late_bound,"<=",late_cap[t,j])
    }
    add(balance,"=",gross[t,j]-receipts[t,j]-if(t==1L) start[j] else 0)
    if (any(bill[j,]!=0)) {
      if (t>1L) material[2L*size+index[t-1L,j]] <- -1
      add(material,"<=",receipts[t,j]+if(t==1L) start[j] else 0)
    }
    link <- row
    link[k] <- lot[t,j]
    link[size+k] <- -upper[t,j]
    add(link,"<=",0)
    link[size+k] <- -max(1,minimum[t,j])
    add(link,">=",0)
    if (!is.na(fixed[t,j])) {
      commit <- row
      commit[k] <- lot[t,j]
      add(commit,"=",fixed[t,j])
    }
    if (t==periods) {
      end <- row
      end[2L*size+k] <- 1
      add(end,"=",target[j])
    }
  }
  for (t in seq_len(periods)) {
    machine <- row
    machine[index[t,]] <- run_load[t,]*lot[t,]
    machine[size+index[t,]] <- activation[t,]
    for (f in families) {
      trigger <- family_index[t,f]
      flags <- size+index[t,match(names(family_for)[family_for==f],items)]
      for (active in flags) {
        link <- row
        link[active] <- 1
        link[trigger] <- -1
        add(link,"<=",0)
      }
      link <- row
      link[flags] <- -1
      link[trigger] <- 1
      add(link,"<=",0)
      machine[trigger] <- family_load[t,f]
    }
    if(flex) {
      machine[extra_index[t]] <- -1
      limit <- row
      limit[extra_index[t]] <- 1
      add(limit,"<=",extra_cap[t])
    }
    add(machine,"<=",regular[t])
  }
  coefs <- c(cost*lot,setup,hold,family_cost)
  if(flex) coefs <- c(coefs,buy_price,late_price,numeric(size),extra_price)
  received_orders <- function(buy) {
    deliveries <- matrix(0,periods,length(items))
    for(j in seq_along(items)) for(t in which(buy[,j]>0)) {
      delivery <- t+as.double(lead[t,j])
      .p_check(delivery<=periods,"ERR_SOLUTION_CHECK")
      deliveries[delivery,j] <- .p_limit(deliveries[delivery,j]+buy[t,j])
    }
    deliveries
  }
  replay <- function(x) {
    production <- matrix(x[seq_len(size)],nrow=periods)*lot
    ending <- matrix(x[2L*size+seq_len(size)],nrow=periods)
    previous <- rbind(start,ending[-periods,,drop=FALSE])
    consumed <- production %*% t(bill)
    incoming <- receipts
    change_backlog <- 0
    if(flex) {
      buy <- matrix(x[buy_index],periods)
      arrears <- matrix(x[late_index],periods)
      .p_check(all(buy>=0 & buy<=buy_cap) && all(arrears>=0 & arrears<=late_cap) &&
               all(ending*arrears==0),"ERR_SOLUTION_CHECK")
      deliveries <- received_orders(buy)
      incoming <- receipts+deliveries
      change_backlog <- arrears-rbind(rep(0,length(items)),arrears[-periods,,drop=FALSE])
    }
    .p_check(all(consumed<=previous+incoming),"ERR_SOLUTION_CHECK")
    used <- rowSums(production*run_load+(production>0)*activation)
    active_families <- matrix(FALSE,periods,length(families),dimnames=list(NULL,families))
    for (f in families) {
      members <- match(names(family_for)[family_for==f],items)
      active_families[,f] <- rowSums(production[,members,drop=FALSE])>0
      .p_check(all(active_families[,f]==x[family_index[,f]]),"ERR_SOLUTION_CHECK")
    }
    used <- used+rowSums(active_families*family_load)
    family_total <- .p_limit(sum(active_families*family_cost))
    .p_check(all(production<=upper) && all(production>=0 & ending>=0) && all(ending==previous+incoming+production-gross-consumed+change_backlog) &&
               all(ending[periods,]==target) && all(used<=supply) && all(production==0|production>=minimum) &&
               all(is.na(fixed)|production==fixed),"ERR_SOLUTION_CHECK")
    total <- .p_limit(family_total+sum((production>0)*setup+production*cost+ending*hold))
    per_item <- function(x) stats::setNames(lapply(seq_along(items),function(j) as.list(unname(x[,j]))),items)
    out <- list(production=per_item(production),ending_inventory=per_item(ending),
                capacity_used=as.list(unname(used)),total_cost=.p_txt(total))
    if(flex) {
      ot <- x[extra_index]
      .p_check(all(ot==pmax(used-regular,0)) && all(ot<=extra_cap),"ERR_SOLUTION_CHECK")
      charges <- c(production=sum(production*cost),setup=family_total+sum((production>0)*setup),
                   holding=sum(ending*hold),outsourcing=sum(buy*buy_price),overtime=sum(ot*extra_price),
                   backlog=sum(arrears*late_price))
      out$outsourced_orders <- per_item(buy)
      out$outsourced_receipts <- per_item(deliveries)
      out$ending_backlog <- per_item(arrears)
      out$overtime_used <- as.list(unname(ot))
      out$regular_capacity_used <- as.list(unname(used-ot))
      out$cost_breakdown <- lapply(charges,.p_txt)
      out$total_cost <- .p_txt(.p_limit(sum(charges)))
    }
    if (bound_details) out$activation_bounds <- stats::setNames(lapply(seq_along(items),function(j)
      lapply(seq_len(periods),function(t) list(period=t-1L,lot_limit=unname(upper[t,j]%/%lot[t,j]),
        unit_limit=unname(upper[t,j]),availability_units=if(!is.na(availability_limits[t,j])) availability_limits[t,j],capacity_units=unname(cap_units[t,j]),horizon_units=unname(total_units[j]),lot_multiple=unname(lot[t,j])))),items)
    components <- items[rowSums(bill)>0]
    if (length(components)) out$component_consumption <- stats::setNames(
      lapply(components,function(k) as.list(unname(consumed[,k]))),components)
    if (length(families)) {
      out$family_setups <- stats::setNames(lapply(families,function(f)
        as.list(unname(active_families[,f]))),families)
      out$family_setup_cost <- .p_txt(family_total)
    }
    out
  }
  matrix_rows <- do.call(rbind,rows)
  lot_max <- upper%/%lot
  candidate <- function(counts) {
    production <- matrix(counts[seq_len(size)],nrow=periods)*lot
    incoming <- receipts
    if(flex) {
      buy <- matrix(counts[size+seq_len(size)],nrow=periods)
      incoming <- receipts+received_orders(buy)
    }
    stock <- start
    ending <- matrix(0,periods,length(items))
    consumption <- production %*% t(bill)
    for(t in seq_len(periods)) {
      stock <- stock+incoming[t,]+production[t,]-gross[t,]-consumption[t,]
      ending[t,] <- stock
    }
    x <- numeric(cols)
    x[seq_len(size)] <- counts[seq_len(size)]
    x[size+seq_len(size)] <- as.numeric(production>0)
    x[2L*size+seq_len(size)] <- as.vector(ending)
    if(flex) {
      x[2L*size+seq_len(size)] <- pmax(as.vector(ending),0)
      x[late_index] <- pmax(-as.vector(ending),0)
      x[sign_index] <- as.vector(ending)>0
      x[buy_index] <- as.vector(buy)
    }
    for(f in families) {
      members <- match(names(family_for)[family_for==f],items)
      x[family_index[,f]] <- rowSums(production[,members,drop=FALSE])>0
    }
    if(flex) {
      use <- rowSums(production*run_load+(production>0)*activation)+rowSums(matrix(x[family_index],periods)*family_load)
      x[extra_index] <- pmax(0,use-regular)
    }
    if(any(x<0)) return(NULL)
    activity <- as.numeric(matrix_rows%*%x)
    if(any((dir=="=" & activity!=rhs) | (dir=="<=" & activity>rhs) | (dir==">=" & activity<rhs))) return(NULL)
    x
  }
  if(all(coefs>=0)) {
    cost_floor <- sum(pmax(0,colSums(gross)+target-start-colSums(receipts))*apply(cost,2L,min))
  } else {
    stock_bound <- matrix(rep(start+colSums(receipts+cap_units),each=periods),nrow=periods)
    cost_floor <- sum(pmin(coefs,0)*c(lot_max,rep(1,size),stock_bound,rep(1,length(family_cost))))
  }
  if(flex) cost_floor <- sum(pmax(0,colSums(gross)+target-start-colSums(receipts))*apply(pmin(cost,buy_price),2,min))
  controls <- if(flex) cbind(index,buy_index) else index
  maxima <- if(flex) cbind(lot_max,buy_cap) else lot_max
  list(controls=controls,control_max=maxima,flex=flex,lex=if(flex) c(controls,extra_index) else as.vector(index),
       coefs=coefs,impossible=any(total_units<0),lot_max=lot_max,cost_floor=cost_floor,candidate=candidate,matrix=matrix_rows,directions=dir,rhs=rhs,binary=c(size+seq_len(size),as.vector(family_index),if(flex) as.vector(sign_index)),
       integer=c(as.vector(controls),if(flex) extra_index), index=index, items=items,replay=replay)

}


# Fix the integer objective, then minimise the explicitly ordered decisions one
# at a time. Previously fixed optima are checked against the rounded incumbent.
.c_lex_milp <- function(coefs,matrix,directions,rhs,binary,integer,choices,infeasible_code) {
  nonzero <- abs(coefs[coefs!=0])
  divisor <- if(length(nonzero)) Reduce(.p_gcd,nonzero) else 1
  objective <- coefs/divisor
  optimise <- function(goal) lpSolve::lp("min",goal,matrix,directions,rhs,binary.vec=binary,int.vec=integer)
  proven <- function(goal) {
    fit <- optimise(goal)
    while(fit$status==0L) {
      x <- round(fit$solution)
      .p_check(max(abs(x-fit$solution))<1e-6,"ERR_SOLUTION_CHECK")
      incumbent <- .p_limit(sum(goal*x))
      if(incumbent==0 && all(goal>=0)) break
      # Objective values are integral. A strictly better feasible solution
      # contradicts the first MIP termination; retain it and tighten again.
      probe <- lpSolve::lp("min",goal,rbind(matrix,goal),c(directions,"<="),c(rhs,incumbent-1),
                           binary.vec=binary,int.vec=integer)
      if(probe$status==2L) break
      if(probe$status!=0L) return(probe)
      .p_check(sum(goal*round(probe$solution))<incumbent,"ERR_SOLUTION_CHECK")
      fit <- probe
    }
    fit
  }
  fit <- proven(objective)
  if (fit$status==2L) return(list(status="INFEASIBLE",code=infeasible_code))
  if (fit$status!=0L) return(list(status="NOT_SOLVED",code="ERR_INTEGER_SOLVER"))
  x <- round(fit$solution)
  best <- .p_limit(sum(coefs*x))
  if (any(objective!=0)) {
    matrix <- rbind(matrix,objective)
    directions <- c(directions,"=")
    rhs <- c(rhs,best/divisor)
  }
  locked <- numeric()
  for (k in choices) {
    goal <- numeric(length(coefs))
    goal[k] <- 1
    if (x[k]>0) {
      fit <- proven(goal)
      if (fit$status!=0L) return(list(status="NOT_SOLVED",code="ERR_INTEGER_SOLVER"))
      x <- round(fit$solution)
      .p_check(max(abs(x-fit$solution))<1e-6 && .p_limit(sum(coefs*x))==best &&
               all(x[choices[seq_along(locked)]]==locked),"ERR_SOLUTION_CHECK")
    }
    locked <- c(locked,x[k])
    matrix <- rbind(matrix,goal)
    directions <- c(directions,"=")
    rhs <- c(rhs,x[k])
  }
  list(solution=x,objective=best)
}

.c_solve_lots <- function(arguments,budget=NULL) {
  scenarios <- arguments$scenarios
  info <- arguments$information_sets
  arguments[c("scenarios","information_sets")] <- NULL
  if (is.null(scenarios)) {
    .p_check(is.null(info),"ERR_INFORMATION_SETS")
    model <- do.call(.c_lot_model,arguments)
    if (!is.null(budget)) return(.c_bounded_lots(list(base=model),list(base=.q(1)),
      list(base=rep("base",length(arguments$capacity))),budget,FALSE))
    solve <- .c_lex_milp(model$coefs,model$matrix,model$directions,model$rhs,model$binary,model$integer,
                         model$lex,"ERR_NO_FEASIBLE_LOT_PLAN")
    if (!is.null(solve$status)) return(solve)
    result <- model$replay(solve$solution)
    .p_check(.p_dec(result$total_cost)==solve$objective,"ERR_SOLUTION_CHECK")
    return(result)
  }
  states <- .p_named(scenarios)
  ids <- .p_sort(names(states))
  .p_check(length(ids)>0L && setequal(ids,names(info)),"ERR_INFORMATION_SETS")
  weights <- lapply(states[ids],function(r) .q_nonnegative(r$weight))
  .p_check(all(vapply(weights,function(v) v[1L]>0,TRUE)) &&
           .q_cmp(Reduce(.q_plus,weights,init=.q(0)),.q(1))==0,"ERR_PROBABILITIES")
  denominator <- Reduce(function(a,b) .p_limit(a/.p_gcd(a,b)*b),vapply(weights,"[[",0,2L),init=1)
  weight <- vapply(weights,function(q) .p_limit(q[1L]*(denominator/q[2L])),0)
  periods <- length(arguments$capacity)
  items <- .p_sort(names(arguments$demand))
  nodes <- vapply(info[ids],function(path) {
    .p_check(length(path)==periods,"ERR_INFORMATION_SETS")
    vapply(path,.p_id,"")
  },character(periods))
  nodes <- matrix(nodes,nrow=periods,ncol=length(ids),dimnames=list(NULL,ids))
  if (periods>1L) for (t in 2:periods) {
    parents <- split(nodes[t-1L,],nodes[t,])
    .p_check(all(vapply(parents,function(p) length(unique(p))==1L,TRUE)),"ERR_INFORMATION_MERGE")
  }
  models <- lapply(states[ids],function(state) {
    .p_check(all(names(state) %in% c("id","weight","demand","capacity","available_qty","material_receipts")),"ERR_SCENARIO_OVERRIDE")
    a <- arguments
    overrides <- intersect(names(state),c("demand","capacity","available_qty","material_receipts"))
    a[overrides] <- state[overrides]
    .p_check(setequal(names(a$demand),items) && length(a$capacity)==periods,"ERR_SCENARIO_COVERAGE")
    do.call(.c_lot_model,a)
  })
  if (!is.null(budget)) return(.c_bounded_lots(models,weights,info,budget,TRUE))
  widths <- vapply(models,function(m) length(m$coefs),0L)
  starts <- cumsum(widths)-widths
  heights <- vapply(models,function(m) length(m$rhs),0L)
  row_starts <- cumsum(heights)-heights
  constraints <- matrix(0,sum(heights),sum(widths))
  vectors <- function(field) unlist(lapply(models,"[[",field),use.names=FALSE)
  absolute <- function(field) unlist(Map(function(m,start) m[[field]]+start,models,starts),use.names=FALSE)
  coef <- numeric(sum(widths))
  for (i in seq_along(ids)) {
    columns <- starts[i]+seq_len(widths[i])
    constraints[row_starts[i]+seq_len(heights[i]),columns] <- models[[i]]$matrix
    coef[columns] <- .p_limit(models[[i]]$coefs*weight[i])
  }
  dir <- vectors("directions")
  rhs <- vectors("rhs")
  # Production is chosen at the information node prior to learning subsequent states.
  for (t in seq_len(periods)) for (group in split(seq_along(ids),nodes[t,])) {
    base <- group[1L]
    for (i in group[-1L]) {
      v <- models[[i]]$controls[t,]
      equal <- matrix(0,length(v),length(coef))
      equal[cbind(seq_along(v),starts[base]+v)] <- 1
      equal[cbind(seq_along(v),starts[i]+v)] <- -1
      constraints <- rbind(constraints,equal)
      dir <- c(dir,rep("=",length(v)))
      rhs <- c(rhs,numeric(length(v)))
    }
  }
  solve <- .c_lex_milp(coef,constraints,dir,rhs,absolute("binary"),absolute("integer"),
                        absolute("lex"),"ERR_NO_FEASIBLE_LOT_PLAN")
  if (!is.null(solve$status)) return(solve)
  out <- Map(function(m,start) m$replay(solve$solution[start+seq_along(m$coefs)]),models,starts)
  expected <- Reduce(.q_plus,Map(function(w,p) .q_mul(w,.q(p$total_cost)),weights,out),init=.q(0))
  observed <- .q_div(.q_reduce(solve$objective,denominator),.q(1e6))
  .p_check(.q_cmp(expected,observed)==0,"ERR_SOLUTION_CHECK")
  policy <- lapply(seq_len(periods),function(t) {
    lapply(split(seq_along(ids),nodes[t,]),function(g) {
      decisions <- lapply(g,function(i) lapply(out[[i]]$production,"[[",t))
      .p_check(all(vapply(decisions,identical,TRUE,decisions[[1L]])),"ERR_SOLUTION_CHECK")
      decisions[[1L]]
    })
  })
  result <- list(scenarios=out,expected_cost=.q_text(expected),policy=stats::setNames(policy,as.character(seq_len(periods)-1L)))
  if(models[[1]]$flex) result$purchase_policy <- .c_purchase_policy(out,nodes)
  result
}


.c_purchase_policy <- function(out,nodes) {
  periods <- nrow(nodes)
  policy <- lapply(seq_len(periods),function(t)
    lapply(split(seq_along(out),nodes[t,]),function(g) {
      amounts <- lapply(g,function(i) lapply(out[[i]]$outsourced_orders,"[[",t))
      .p_check(all(vapply(amounts,identical,TRUE,amounts[[1]])),"ERR_RECOURSE_CHECK")
      amounts[[1]]
    }))
  stats::setNames(policy,as.character(seq_len(periods)-1L))
}
