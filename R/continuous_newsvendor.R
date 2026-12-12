# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.nv_bounded <- function(demand, under, over, grid, detail) {
  if (demand$family == "uniform") {
    .scm_require(setequal(names(demand), c("family", "low", "high")), "ERR_DEMAND_DISTRIBUTION")
    intervals <- list(list(low=demand$low, high=demand$high, prob=1))
  } else {
    .scm_require(setequal(names(demand), c("family", "intervals")) && is.list(demand$intervals), "ERR_DEMAND_DISTRIBUTION")
    intervals <- demand$intervals
  }
  bins <- list()
  mass <- mean <- .q(0)
  for (row in intervals) {
    .scm_require(setequal(names(row),c("low","high","prob")),"ERR_DEMAND_DISTRIBUTION")
    a <- .q_nonnegative(row$low)
    b <- .q_nonnegative(row$high)
    p <- .q_nonnegative(row$prob)
    width <- .q_plus(b,a,-1)
    .scm_require(width[1]>0,"ERR_DEMAND_DISTRIBUTION")
    if(p[1]==0) next
    center <- .q_div(.q_plus(a,b),.q(2))
    mass <- .q_plus(mass,p)
    mean <- .q_plus(mean,.q_mul(p,center))
    bins <- c(bins,list(list(a=a,b=b,p=p,width=width,center=center)))
  }
  .scm_require(.q_cmp(mass,.q(1))==0,"ERR_PROBABILITIES")
  bins <- bins[order(vapply(bins,function(bin) .q_value(bin$a),0))]
  if(length(bins)>1L) for(i in 2:length(bins))
    .scm_require(.q_cmp(bins[[i-1L]]$b,bins[[i]]$a)<=0,"ERR_OVERLAPPING_INTERVALS")
  target <- .q_div(under,.q_plus(under,over))
  evaluate <- function(q) {
    short <- excess <- cdf <- .q(0)
    for (bin in bins) {
      if (.q_cmp(q,bin$a)<=0) {
        short <- .q_plus(short,.q_mul(bin$p,.q_plus(bin$center,q,-1)))
      } else if (.q_cmp(q,bin$b)>=0) {
        excess <- .q_plus(excess,.q_mul(bin$p,.q_plus(q,bin$center,-1)))
        cdf <- .q_plus(cdf,bin$p)
      } else {
        density <- .q_div(bin$p,bin$width)
        left <- .q_plus(q,bin$a,-1)
        right <- .q_plus(bin$b,q,-1)
        short <- .q_plus(short,.q_div(.q_mul(density,.q_mul(right,right)),.q(2)))
        excess <- .q_plus(excess,.q_div(.q_mul(density,.q_mul(left,left)),.q(2)))
        cdf <- .q_plus(cdf,.q_mul(density,left))
      }
    }
    list(short=short,excess=excess,cdf=cdf,cost=.q_plus(.q_mul(under,short),.q_mul(over,excess)))
  }
  if (is.null(grid)) {
    qty <- acc <- .q(0)
    if(target[1]>0) for(bin in bins) {
      next_mass <- .q_plus(acc,bin$p)
      if(.q_cmp(next_mass,target)>=0) {
        qty <- .q_plus(bin$a,.q_mul(bin$width,.q_div(.q_plus(target,acc,-1),bin$p)))
        break
      }
      acc <- next_mass
    }
    solution <- evaluate(qty)
  } else {
    solution <- NULL
    for(q in grid) {
      trial <- evaluate(q)
      if(is.null(solution) || .q_cmp(trial$cost,solution$cost)<0 ||
         (.q_cmp(trial$cost,solution$cost)==0 && .q_cmp(q,qty)<0)) {
        qty <- q
        solution <- trial
      }
    }
  }
  out <- list(qty=.q_text(qty),critical_fractile=.q_text(target),expected_cost=.q_text(solution$cost))
  if(detail) out <- c(out,list(expected_demand=.q_text(mean),expected_shortage=.q_text(solution$short),
    expected_excess=.q_text(solution$excess),expected_shortage_cost=.q_text(.q_mul(under,solution$short)),
    expected_excess_cost=.q_text(.q_mul(over,solution$excess)),cycle_service_probability=.q_text(solution$cdf),
    fill_rate=.q_text(.q_plus(.q(1),.q_div(solution$short,mean),-1))))
  out
}

.nv_exponential <- function(demand, under, over, grid, detail) {
  .scm_require(setequal(names(demand),c("family","mean")),"ERR_DEMAND_DISTRIBUTION")
  mu <- .q_nonnegative(demand$mean)
  .scm_require(mu[1]>0,"ERR_DEMAND_DISTRIBUTION")
  m <- .q_value(mu)
  target <- .q_div(under,.q_plus(under,over))
  if(over[1]==0 && is.null(grid)) return(list(status="NOT_ATTAINED",code="NO_FINITE_OPTIMUM",
                                               qty=NULL,critical_fractile="1",cost_infimum="0"))
  text <- function(x) {
    .scm_require(is.finite(x),"ERR_NUMERIC_RANGE")
    format(as.numeric(sprintf("%.14g",x)),digits=14,scientific=FALSE,trim=TRUE,decimal.mark=".")
  }
  if(over[1]>0) cutoff <- log1p(.q_value(under)/.q_value(over))
  if(is.null(grid)) {
    q <- m*cutoff
    q_text <- text(q)
  } else {
    values <- vapply(grid,.q_value,0)
    ids <- vapply(grid,.q_text,"")
    grid <- grid[order(values)]
    grid <- grid[!duplicated(ids[order(values)])]
    q <- grid[[1L]]
    if(over[1]==0) q <- grid[[length(grid)]]
    else if(under[1]>0 && length(grid)>1L) for(i in seq.int(2L,length(grid))) {
      higher <- grid[[i]]
      width <- .q_value(.q_plus(higher,q,-1))/m
      .scm_require(width>0,"ERR_NUMERIC_RANK")
      correction <- if(width<0.001) width/2-width^2/24+width^4/2880 else log(width/(-expm1(-width)))
      start <- .q_value(q)/m
      change <- start-cutoff+correction
      .scm_require(abs(change)>16*.Machine$double.eps*max(start,cutoff,abs(correction)),"ERR_NUMERIC_RANK")
      if(change>0) break
      q <- higher
    }
    q_text <- .q_text(q)
    q <- .q_value(q)
  }
  x <- q/m
  short <- m*exp(-x)
  fill <- -expm1(-x)
  .scm_require(short>0 && is.finite(x),"ERR_NUMERIC_RANGE")
  excess <- if(x<0.01) m*x^2*(0.5+x*(-1/6+x*(1/24+x*(-1/120+x*(1/720-x/5040))))) else m*(x+expm1(-x))
  short_cost <- .q_value(under)*short
  extra_cost <- .q_value(over)*excess
  out <- list(qty=q_text,critical_fractile=.q_text(target),expected_cost=text(short_cost+extra_cost))
  if(detail) out <- c(out,list(expected_demand=.q_text(mu),expected_shortage=text(short),expected_excess=text(excess),
    expected_shortage_cost=text(short_cost),expected_excess_cost=text(extra_cost),
    cycle_service_probability=text(fill),fill_rate=text(fill)))
  out
}

.nv_continuous <- function(demand, under, over, feasible_quantities, detail) {
  .scm_require(is.character(demand$family) && length(demand$family)==1 &&
               demand$family %in% c("uniform","piecewise_uniform","exponential"),"ERR_DEMAND_DISTRIBUTION")
  grid <- NULL
  if(!is.null(feasible_quantities)) {
    .scm_require(length(feasible_quantities)>0,"ERR_NO_FEASIBLE_LOT")
    grid <- lapply(feasible_quantities,.q_nonnegative)
  }
  if(demand$family=="exponential") .nv_exponential(demand,under,over,grid,detail)
  else .nv_bounded(demand,under,over,grid,detail)
}
