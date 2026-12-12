# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

multiechelon_echelon_stock <- function(root, edges, inventory, transit, external_backorders, detail=FALSE) {
  inp <- as.list(environment())
  .p_seed("multiechelon.echelon_stock",inp,function() {
    root <- .p_id(root)
    graph <- .p_edges(edges,FALSE)
    in_scope <- root
    for (node in graph$order) {
      if (node %in% in_scope) {
        children <- Filter(function(e) e$parent==node,graph$edges)
        in_scope <- union(in_scope,vapply(children,"[[","","child"))
      }
    }
    inv <- .p_named(inventory)
    moving <- .p_named(transit)
    .p_check(!length(intersect(names(inv),names(moving))))
    amount <- function(r,member) {
      q <- .p_dec(r$qty)
      .p_check(is.logical(r$disposal_right) && length(r$disposal_right)==1L && !is.na(r$disposal_right))
      if (r$disposal_right && member) q else 0
    }
    physical <- .p_limit(sum(vapply(inv,function(r) amount(r,r$node %in% in_scope),0)))
    flow <- .p_limit(sum(vapply(moving,function(r) amount(r,r$from %in% in_scope && r$to %in% in_scope),0)))
    .p_check(.ec_bool(detail))
    if (length(external_backorders) && is.null(names(external_backorders))) {
      arrears <- .p_named(external_backorders)
      arrears <- Filter(function(r) .p_id(r$node) %in% in_scope,arrears)
      amounts <- lapply(arrears,function(r) .p_dec(r$qty))
    } else {
      amounts <- lapply(external_backorders[intersect(names(external_backorders),in_scope)],.p_dec)
    }
    debt <- .p_limit(sum(unlist(amounts)))
    out <- list(nodes=as.list(.p_sort(in_scope)),on_hand=.p_txt(physical),in_transit=.p_txt(flow),
                external_backorders=.p_txt(debt),echelon_stock=.p_txt(.p_limit(physical+flow-debt)))
    if (detail) {
      local <- stats::setNames(as.list(numeric(length(in_scope))),in_scope)
      for (r in inv) if (r$disposal_right && r$node %in% in_scope)
        local[[r$node]] <- .p_limit(local[[r$node]]+.p_dec(r$qty))
      out$installation_on_hand <- lapply(local[.p_sort(names(local))],.p_txt)
      ids <- function(rows) as.list(.p_sort(names(rows)))
      out$included_ids <- list(stock=ids(Filter(function(r) r$disposal_right && r$node %in% in_scope,inv)),
                               transit=ids(Filter(function(r) r$disposal_right && r$from %in% in_scope &&
                                                 r$to %in% in_scope,moving)),backorders=ids(amounts))
    }
    out
  })
}

multiechelon_risk_pooling <- function(means=NULL,covariance=NULL,weights=NULL,service_factor=NULL,
                                     joint_scenarios=NULL,service_probability=NULL,holding_cost=0,
                                     pooled_access_cost=0,separate_access_cost=0,customer_delivery=NULL) {
  .scm_calculate("multiechelon.risk_pooling",as.list(environment()),{
    if (!is.null(customer_delivery)) {
      d <- customer_delivery
      .scm_require(setequal(names(d),c("promised_days","separate_days","pooled_days")) &&
                   all(lengths(d)==length(weights)) && length(weights)>0,"ERR_CUSTOMER_SERVICE_TIME")
      promised <- vapply(d$promised_days,.p_day,integer(1))
      outcome <- multiechelon_risk_pooling(means,covariance,weights,service_factor,joint_scenarios,service_probability,
                                           holding_cost,pooled_access_cost,separate_access_cost)
      if(outcome$status!="OK") c(list(status=outcome$status),outcome$value) else {
      delivery <- list()
      eligible <- list()
      for(mode in c("separate","pooled")) {
        late <- pmax(0,vapply(d[[paste0(mode,"_days")]],.p_day,integer(1))-promised)
        delivery[[paste0(mode,"_late_days")]] <- as.list(unname(late))
        delivery[[paste0(mode,"_feasible")]] <- all(late==0)
        if(all(late==0)) eligible <- c(eligible,list(mode))
      }
      delivery$eligible_modes <- eligible
      c(outcome$value,list(delivery=delivery),if(!length(eligible)) list(status="INFEASIBLE",code="ERR_CUSTOMER_SERVICE_TIME"))
      }
    } else if (!is.null(joint_scenarios)) {
      .scm_require(is.null(means) && is.null(covariance) && is.null(service_factor))
      states <- .p_named(joint_scenarios)
      factors <- lapply(weights,.q_nonnegative)
      .scm_require(length(factors)>0L && length(states)>0L)
      override <- vapply(states,function(s) "pooled_demand" %in% names(s),TRUE)
      .scm_require(all(override) || !any(override),"ERR_POOLED_EXPOSURE")
      local <- vector("list",length(factors))
      pooled <- list()
      for (s in states) {
        .scm_require(length(s$demand)==length(factors))
        total <- .q(0)
        for (i in seq_along(factors)) {
          x <- .q_mul(factors[[i]],.q_nonnegative(s$demand[[i]]))
          local[[i]][[length(local[[i]])+1L]] <- list(qty=.q_text(x),prob=s$weight)
          total <- .q_plus(total,x)
        }
        pooled[[length(pooled)+1L]] <- list(qty=if(all(override)) s$pooled_demand else .q_text(total),prob=s$weight)
      }
      distribution <- function(support) {
        estimate <- inventory_safety_stock(protection_distribution=support,service_probability=service_probability)
        .scm_require(estimate$status=="OK",estimate$value$code)
        lapply(estimate$value,.q)
      }
      pool <- distribution(pooled)
      separate <- lapply(local,distribution)
      summed <- function(field) Reduce(.q_plus,lapply(separate,"[[",field),init=.q(0))
      target <- summed("reorder_point")
      safety <- summed("safety_stock")
      h <- .q_nonnegative(holding_cost)
      pool_cost <- .q_plus(.q_mul(h,pool$reorder_point),.q_nonnegative(pooled_access_cost))
      original_cost <- .q_plus(.q_mul(h,target),.q_nonnegative(separate_access_cost))
      lapply(list(pooled_mean=pool$mean,pooled_variance=pool$variance,pooled_safety_stock=pool$safety_stock,
                  separate_safety_stock=safety,safety_stock_difference=.q_plus(safety,pool$safety_stock,-1),
                  pooled_target=pool$reorder_point,separate_target=target,pooled_cost=pool_cost,
                  separate_cost=original_cost,cost_saving=.q_plus(original_cost,pool_cost,-1)),.q_text)
    } else {
    .scm_require(is.null(service_probability) && all(vapply(list(holding_cost,pooled_access_cost,separate_access_cost),
                 .scm_nonnegative,0)==0))
    mu <- vapply(means,.scm_nonnegative,0)
    w <- vapply(weights,.scm_nonnegative,0)
    cov <- .d_mat(covariance)
    z <- .scm_nonnegative(service_factor)
    n <- length(mu)
    .scm_require(n>0 && length(w)==n && identical(dim(cov),c(n,n)) && all(diag(cov)>=0))
    positive <- diag(cov)>0
    .scm_require(all(cov[!positive,,drop=FALSE]==0) && all(cov[,!positive,drop=FALSE]==0),"ERR_NON_PSD_COVARIANCE")
    if (any(positive)) {
        deviations <- sqrt(diag(cov)[positive])
        corr <- cov[positive,positive,drop=FALSE]/outer(deviations,deviations)
        .scm_require(all(is.finite(corr)),"ERR_NON_PSD_COVARIANCE")
        tolerance <- 32*nrow(corr)*.Machine$double.eps
        .scm_require(max(abs(corr-t(corr)))<=tolerance)
        .scm_require(min(eigen((corr+t(corr))/2,symmetric=TRUE,only.values=TRUE)$values)>= -tolerance,
                     "ERR_NON_PSD_COVARIANCE")
    }
    variance <- max(0,drop(crossprod(w,cov %*% w)))
    pooled <- z*sqrt(variance)
    separate <- z*sum(w*sqrt(diag(cov)))
    list(pooled_mean=sum(w*mu),pooled_variance=variance,pooled_safety_stock=pooled,
         separate_safety_stock=separate,safety_stock_difference=separate-pooled)
    }
  })
}

multiechelon_guaranteed_service <- function(stages,demand_basis="stage",detail=FALSE) {
  inp <- as.list(environment())
  .p_seed("multiechelon.guaranteed_service",inp,function() {
    .p_check(is.logical(detail) && length(detail)==1L && !is.na(detail))
    if (detail || !identical(demand_basis,"stage") || any(vapply(stages,function(s) any(c("parents","external_service_max","capacity_per_period","parent_mode") %in% names(s)),FALSE)))
      return(.ech_assembly(stages,demand_basis,detail))
    rows <- .p_named(stages)
    parents <- lapply(rows,function(r) if (!is.null(r$parent)) .p_id(r$parent) else character())
    .p_check(all(unlist(parents,use.names=FALSE) %in% names(rows)))
    order <- rev(.p_topology(parents,"ERR_NETWORK_CYCLE"))
    children <- lapply(names(rows),function(k) names(Filter(function(par) identical(par,k),parents)))
    names(children) <- names(rows)
    options <- lapply(rows,function(r) {
      times <- vapply(r$service_times,.p_day,0L)
      .p_check(length(times)>0 && !anyDuplicated(times))
      sort(times)
    })
    tables <- list()
    for (k in order) {
      r <- rows[[k]]
      before <- parents[[k]]
      inbound <- if (length(before)) options[[before]] else .p_day(r$inbound_service)
      work <- .p_day(r$processing_time)
      bound <- .ech_curve(r$demand_bound)
      mu <- .tariff_decimal(r$mean_demand)
      h <- .tariff_decimal(r$holding_cost)
      table <- list()
      for (t in inbound) {
        best <- NULL
        for (s in options[[k]]) {
          exposure <- max(0,t+as.double(work)-s)
          .p_check(exposure < length(bound),"ERR_DEMAND_BOUND_HORIZON")
          ss <- .ech_buffer(bound,mu,exposure)
          cost <- .tariff_product(ss,h)
          detail <- stats::setNames(list(list(service_time=s,exposure=exposure,safety_stock=.tariff_text(ss))),k)
          for (ch in children[[k]]) {
            sub <- tables[[ch]][[as.character(s)]]
            cost <- .tariff_sum(cost,sub$cost)
            detail <- c(detail,sub$decisions)
          }
          if (is.null(best) || .tariff_cmp(cost,best)<0) {
            best <- cost
            table[[as.character(t)]] <- list(cost=cost,decisions=detail)
          }
        }
      }
      tables[[k]] <- table
    }
    cost <- .tariff_decimal(0)
    decisions <- stats::setNames(list(),character())
    for (k in names(rows)[!lengths(parents)]) {
      ans <- tables[[k]][[as.character(rows[[k]]$inbound_service)]]
      cost <- .tariff_sum(cost,ans$cost)
      decisions <- c(decisions,ans$decisions)
    }
    list(stages=decisions,holding_cost=.tariff_text(cost))
  })
}

multiechelon_rebalance <- function(opening,demand,protected,lanes,shortage_cost,dated=NULL) {
  inp <- as.list(environment())
  .p_seed("multiechelon.rebalance",inp,function() {
    if (!is.null(dated)) return(.ech_dated(opening,demand,protected,lanes,shortage_cost,dated))
    nodes <- .p_sort(names(opening))
    .p_check(setequal(names(demand),nodes) && setequal(names(protected),nodes))
    stock <- vapply(opening[nodes],.p_day,0L)
    req <- vapply(demand[nodes],.p_day,0L)
    shield <- vapply(protected[nodes],.p_day,0L)
    .p_check(all(stock >= shield),"ERR_EXISTING_PROTECTION")
    extra <- pmax(stock-shield-req,0)
    short <- pmax(req-(stock-shield),0)
    loss <- .p_dec(shortage_cost)
    src <- stats::setNames(as.list(extra),paste0("S:",nodes))
    dst <- stats::setNames(as.list(short),paste0("D:",nodes))
    src$unmet <- sum(short)
    dst$idle <- sum(extra)
    arcs <- list(.c_arc("balance","unmet","idle",sum(short),"0"))
    for (id in nodes) {
      arcs[[length(arcs)+1L]] <- .c_arc(paste0("idle:",id),paste0("S:",id),"idle",extra[[id]],"0")
      arcs[[length(arcs)+1L]] <- .c_arc(paste0("loss:",id),"unmet",paste0("D:",id),short[[id]],.p_txt(loss))
    }
    links <- .p_named(lanes)
    for (id in names(links)) {
      link <- links[[id]]
      .p_check(link$from %in% nodes && link$to %in% nodes)
      cap <- .p_day(link$capacity)
      freight <- .p_dec(link$unit_cost)
      if (isTRUE(link$eligible) && isTRUE(link$timely) && extra[[link$from]]>0 && short[[link$to]]>0)
        arcs[[length(arcs)+1L]] <- .c_arc(paste0("transfer:",id),paste0("S:",link$from),paste0("D:",link$to),cap,.p_txt(freight))
    }
    plan <- network_min_cost_flow(src,dst,arcs)
    if (plan$status != "OK") return(list(status=plan$status,code=plan$value$code))
    q <- plan$value$flow
    by_lane <- lapply(names(links),function(id) .c_get(q,paste0("transfer:",id)))
    list(transfers=stats::setNames(by_lane,names(links)),unmet=stats::setNames(lapply(nodes,function(id) q[[paste0("loss:",id)]]),nodes),
         total_cost=plan$value$cost,without_transfer_cost=.p_txt(.p_limit(sum(short)*loss)))
  })
}
