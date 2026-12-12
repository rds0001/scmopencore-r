# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.p_stop <- function(code, detail = code) {
  stop(structure(list(message = paste0(code, ": ", detail), call = NULL, code = code),
                 class = c("scm_pilot_error", "scm_input_error", "error", "condition")))
}

.p_check <- function(test, code = "ERR_INVALID_INPUT") {
  if (!isTRUE(test)) .p_stop(code)
}

.p_limit <- function(x) {
  .p_check(all(is.finite(x) & abs(x) < 2^53), "ERR_NUMERIC_RANGE")
  x
}

# Exact six-decimal fixed point. Inputs outside the documented grid fail.
.p_dec <- function(x, nonnegative = TRUE) {
  .p_check(length(x) == 1L && (is.numeric(x) || is.character(x)) && !is.na(x))
  if (is.numeric(x)) {
    .p_check(is.finite(x))
    x <- format(x, digits = 16L, scientific = FALSE, trim = TRUE)
  }
  .p_check(grepl("^[+-]?[0-9]+([.][0-9]+)?$", x))
  bits <- strsplit(sub("^[+-]", "", x), ".", fixed = TRUE)[[1]]
  decimal <- if (length(bits) == 2L) sub("0+$", "", bits[2L]) else ""
  .p_check(nchar(decimal) <= 6L, "ERR_NUMERIC_SCALE")
  value <- as.numeric(paste0(bits[1L], decimal, strrep("0", 6L - nchar(decimal))))
  value <- .p_limit(if (startsWith(x, "-")) -value else value)
  .p_check(!nonnegative || value >= 0)
  value
}

.p_txt <- function(n) {
  .p_limit(n)
  n <- if (n == 0) 0 else n
  whole <- format(abs(n) %/% 1e6, scientific = FALSE, trim = TRUE)
  tail <- sub("0+$", "", sprintf("%06d", as.integer(abs(n) %% 1e6)))
  paste0(if (n < 0) "-", whole, if (nzchar(tail)) paste0(".", tail))
}

.p_gcd <- function(a, b) {
  while (b != 0) {
    rem <- a %% b
    a <- b
    b <- rem
  }
  a
}

.p_ratio <- function(a, b, divisor) {
  .p_check(divisor > 0)
  common <- .p_gcd(abs(a), divisor)
  a <- a / common
  divisor <- divisor / common
  common <- .p_gcd(abs(b), divisor)
  b <- b / common
  divisor <- divisor / common
  .p_check(divisor == 1, "ERR_NUMERIC_SCALE")
  .p_limit(a * b)
}

.p_day <- function(x) {
  .p_check(is.numeric(x) && length(x) == 1L && !is.na(x) &&
             x >= 0 && x < .Machine$integer.max && x == floor(x))
  as.integer(x)
}

.p_id <- function(x) {
  .p_check(is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x))
  x
}

.p_named <- function(rows) {
  .p_check(is.list(rows))
  ids <- vapply(rows, function(row) .p_id(row$id), "")
  .p_check(!anyDuplicated(ids), "ERR_DUPLICATE_ID")
  stats::setNames(rows, ids)
}

.p_sort <- function(x) sort(as.character(x), method = "radix")
.p_map <- function(x, fun) {
  if (!length(x)) return(stats::setNames(list(), character()))
  .p_check(!is.null(names(x)) && all(nzchar(names(x))) && !anyDuplicated(names(x)))
  lapply(x, fun)
}

.p_seed <- function(method, inputs, compute, units = NULL, limits = character()) {
  body <- tryCatch(compute(), scm_input_error = function(e) list(status = "ERROR", code = e$code))
  status <- if (is.null(body$status)) "OK" else body$status
  body$status <- NULL
  .scm_result(method, inputs, body, status = status, units = units, code = body$code,
              limits = limits, context = inputs[intersect(names(inputs),c("as_of","known_at","scenario_id"))])
}

.p_edges <- function(edges, quantities = TRUE, validate = TRUE) {
  .p_check(is.list(edges))
  pairs <- lapply(edges, function(edge) {
    if (quantities || !is.null(names(edge))) {
      parent <- .p_id(edge[["parent"]])
      child <- .p_id(edge[["child"]])
    } else {
      .p_check(length(edge) == 2L)
      parent <- .p_id(edge[[1L]])
      child <- .p_id(edge[[2L]])
    }
    out <- list(parent = parent, child = child)
    if (quantities) {
      out$coefficient <- .p_dec(edge$coefficient)
      out$scrap <- .p_dec(edge$scrap)
      out$mode <- .p_id(edge$scrap_mode)
      .p_check(out$coefficient > 0 && out$mode %in% c("loss", "additive"))
      .p_check(out$mode != "loss" || out$scrap < 1e6)
    }
    out
  })
  parents <- vapply(pairs, "[[", "", "parent")
  children <- vapply(pairs, "[[", "", "child")
  nodes <- .p_sort(unique(c(parents, children)))
  predecessors <- lapply(nodes, function(id) unique(parents[children == id]))
  names(predecessors) <- nodes
  list(edges = pairs, preds = predecessors, order = if (validate) .p_topology(predecessors, "ERR_BOM_CYCLE"))
}

.p_topology <- function(preds, cycle) {
  nodes <- names(preds)
  ordered <- character()
  while (length(ordered) < length(nodes)) {
    pending <- setdiff(nodes, ordered)
    ready <- pending[vapply(preds[pending], function(p) all(p %in% ordered), TRUE)]
    .p_check(length(ready) > 0L, cycle)
    ordered <- c(ordered, .p_sort(ready))
  }
  ordered
}

.p_bom <- function(root, qty, graph) {
  result <- list()
  demand <- list()
  demand[[root]] <- qty
  for (node in unique(c(graph$order, root))) {
    value <- demand[[node]]
    if (is.null(value)) next
    children <- Filter(function(e) e$parent == node, graph$edges)
    if (!length(children)) result[[node]] <- value
    for (edge in children) {
      component <- .p_ratio(value, edge$coefficient, 1e6)
      component <- if (edge$mode == "loss") .p_ratio(component, 1e6, 1e6 - edge$scrap) else
        .p_ratio(component, 1e6 + edge$scrap, 1e6)
      prior <- demand[[edge$child]]
      demand[[edge$child]] <- .p_limit(sum(prior, component))
    }
  }
  result[.p_sort(names(result))]
}

.p_effective <- function(edges, as_of, known_at) {
  Filter(function(e) {
    if (is.null(names(e))) return(TRUE)
    matches <- function(field, bound, when) {
      if (!any(c(field,bound) %in% names(e))) return(TRUE)
      lo <- .p_day(e[[field]])
      hi <- if (is.null(e[[bound]])) Inf else .p_day(e[[bound]])
      .p_check(lo < hi)
      t <- .p_day(when)
      lo <= t && t < hi
    }
    matches("valid_from","valid_to",as_of) && matches("known_from","known_to",known_at)
  },edges)
}

.p_components <- function(edges) {
  Filter(function(e) {
    if (is.null(names(e)) || !("relation" %in% names(e))) return(TRUE)
    .p_check(identical(e$relation,"component") || identical(e$relation,"external_return"),
             "ERR_BOM_RELATION")
    identical(e$relation,"component")
  },edges)
}

.p_cycle <- function(graph) {
  edges <- graph$edges
  dst <- vapply(edges,"[[","","child")
  src <- vapply(edges,"[[","","parent")
  children <- lapply(names(graph$preds),function(k) .p_sort(unique(dst[src==k])))
  names(children) <- names(graph$preds)
  seen <- character()
  cycle <- NULL
  walk <- function(id,path) {
    if (!is.null(cycle)) return()
    i <- match(id,path)
    if (!is.na(i)) {
      ring <- path[i:length(path)]
      first <- match(.p_sort(ring)[1L],ring)
      rotated <- c(ring[first:length(ring)],ring[seq_len(first-1L)])
      cycle <<- as.list(c(rotated,rotated[1L]))
      return()
    }
    if (id %in% seen) return()
    for (child in children[[id]]) walk(child,c(path,id))
    seen <<- c(seen,id)
  }
  for (k in names(children)) if (!k %in% seen && is.null(cycle)) walk(k,character())
  cycle
}

.bom_configured <- function(edges,configuration) {
  if(is.null(configuration)) return(edges)
  .p_id(configuration)
  Filter(function(e) !("configuration" %in% names(e)) || is.null(e[["configuration"]]) ||
           identical(e[["configuration"]],configuration),edges)
}

bom_validate_dag <- function(edges, as_of = NULL, known_at = NULL, detail = FALSE, configuration=NULL) {
  inputs <- as.list(environment())
  .p_seed("bom.validate_dag", inputs, function() {
    .p_check(is.logical(detail) && length(detail)==1L && !is.na(detail))
    active <- .p_effective(.p_components(.bom_configured(edges,configuration)),as_of,known_at)
    for(edge in active) if("coefficient" %in% names(edge))
      .p_check(.ec_signed(edge$coefficient)$sign>0,"ERR_BOM_COEFFICIENT")
    graph <- .p_edges(active, FALSE, FALSE)
    topo <- tryCatch(.p_topology(graph$preds, "ERR_BOM_CYCLE"), scm_pilot_error = function(e) NULL)
    if (is.null(topo)) {
      out <- list(status="ERROR",code="ERR_BOM_CYCLE")
      if (detail) out$cycle <- .p_cycle(graph)
      return(out)
    }
    out <- list(acyclic=TRUE)
    if (detail) out$topological_order <- as.list(topo)
    out
  })
}

bom_explode <- function(root=NULL, qty=NULL, edges, as_of = NULL, known_at = NULL, trace = FALSE, demands=NULL, rounding_policy=NULL, configuration=NULL) {
  inputs <- as.list(environment())
  .p_seed("bom.explode", inputs, function() {
    .p_check(is.logical(trace) && length(trace)==1L && !is.na(trace))
    active <- .p_effective(.p_components(.bom_configured(edges,configuration)),as_of,known_at)
    graph <- .p_edges(active, FALSE)
    leaf <- list()
    branches <- list()
    for (e in active) {
      coef <- .q_nonnegative(e$coefficient)
      scrap <- .q_nonnegative(e$scrap)
      .p_check(coef[1L]>0 && e$scrap_mode %in% c("loss","additive") &&
                 (e$scrap_mode!="loss" || scrap[1L]<scrap[2L]))
      factor <- if (e$scrap_mode=="loss") .m_div(coef,.m_plus(.q(1),scrap,-1)) else .m_mul(coef,.m_plus(.q(1),scrap))
      basis <- if(is.null(e$basis_qty)) .q(1) else .q_nonnegative(e$basis_qty)
      .p_check(basis[1L]>0)
      parent_unit <- rounding_policy$material_units[[e$parent]]
      child_unit <- rounding_policy$material_units[[e$child]]
      parent_basis <- if(is.null(e$parent_uom)) parent_unit else e$parent_uom
      child_basis <- if(is.null(e$child_uom)) child_unit else e$child_uom
      factor <- .m_mul(.m_div(factor,basis),.bom_conversion(e$parent,parent_unit,parent_basis,rounding_policy))
      factor <- .m_mul(factor,.bom_conversion(e$child,child_basis,child_unit,rounding_policy))
      branches[[e$parent]] <- c(branches[[e$parent]],list(list(to=e$child,factor=factor)))
    }
    if(!is.null(demands) || !is.null(rounding_policy) || any(vapply(active,function(e)
      any(c("parent_uom","child_uom","basis_qty") %in% names(e)),FALSE)))
      return(.bom_lots(root,qty,demands,rounding_policy,branches,graph$order,trace))
    root <- .p_id(root)
    net <- stats::setNames(list(.q_nonnegative(qty)),root)
    for (k in unique(c(graph$order,root))) {
      if (is.null(net[[k]])) next
      if (!length(branches[[k]])) leaf[[k]] <- .m_text(net[[k]])
      for (e in branches[[k]]) {
        amt <- .m_mul(net[[k]],e$factor)
        net[[e$to]] <- if(is.null(net[[e$to]])) amt else .m_plus(net[[e$to]],amt)
      }
    }
    out <- list(leaf_requirements=leaf)
    if (trace) {
      lines <- list()
      descend <- function(id,path,quantity) {
        path <- c(path,id)
        children <- branches[[id]]
        if (!length(children)) {
          lines[[length(lines)+1L]] <<- list(path=as.list(path),qty=.m_text(quantity))
          return()
        }
        destinations <- vapply(children,"[[","","to")
        for (i in order(destinations,method="radix")) {
          e <- children[[i]]
          descend(e$to,path,.m_mul(quantity,e$factor))
        }
      }
      descend(root,character(),.q_nonnegative(qty))
      out$lineage <- lines
    }
    out
  })
}

.p_score_wins <- function(a, b) {
  if (!length(b)) return(TRUE)
  diff <- which(a != b)
  length(diff) > 0 && a[diff[1L]] > b[diff[1L]]
}

# Ordered subsets with exact lexicographic objectives and a deterministic ID tie.
.p_allocate <- function(stock, orders) {
  ids <- .p_sort(names(orders))
  .p_check(length(ids) <= 18L, "ERR_ENUMERATION_LIMIT")
  tiers <- sort(unique(vapply(orders, "[[", 0L, "tier")))
  best <- NULL
  bestscore <- NULL
  walk <- function(i, remain, selected, counts, margin) {
    if (i > length(ids)) {
      score <- c(counts, margin)
      if (.p_score_wins(score, bestscore)) {
        bestscore <<- score
        best <<- list(selected = selected, remaining = remain, margin = margin, counts = counts)
      }
      return(invisible(NULL))
    }
    id <- ids[i]
    order <- orders[[id]]
    need <- order$requirements
    remain_after <- remain
    fits <- TRUE
    for (mat in names(need)) {
      available <- remain[[mat]]
      if (is.null(available)) available <- 0
      if (need[[mat]] > available) { fits <- FALSE; break }
      remain_after[[mat]] <- available - need[[mat]]
    }
    if (fits) {
      tier <- as.character(order$tier)
      nextcounts <- counts
      nextcounts[tier] <- nextcounts[tier] + 1L
      walk(i + 1L, remain_after, c(selected, id), nextcounts, .p_limit(margin + order$margin))
    }
    if (!order$mandatory) walk(i + 1L, remain, selected, counts, margin)
  }
  walk(1L, stock, character(), stats::setNames(integer(length(tiers)), as.character(tiers)), 0)
  best
}

.p_portfolio_model <- function(stock, orders) {
  ids <- .p_sort(names(orders))
  if (!length(ids)) return(NULL)
  data <- orders[ids]
  tiers <- vapply(data, "[[", 0L, "tier")
  materials <- .p_sort(unique(c(names(stock),unlist(lapply(data, function(r) names(r$requirements)),use.names=FALSE))))
  terms <- function(values) lapply(which(values!=0),function(i) list(var_id=ids[i],coefficient=.p_txt(values[i])))
  goal <- function(id, values, unit) list(id=id,sense="max",constant="0",lock_tolerance="0",unit=unit,terms=terms(values))
  opts <- lapply(sort(unique(tiers)),function(t) goal(paste0("tier:",t),1e6*(tiers==t),"order"))
  opts <- c(opts,list(goal("margin",vapply(data,"[[",0,"margin"),"currency")),
            lapply(ids,function(id) goal(paste0("id:",id),1e6*(ids==id),"order")))
  variables <- lapply(ids,function(id) list(id=id,kind="B",lower=if(data[[id]]$mandatory) "1" else "0",
                                             upper="1",unit="order"))
  rows <- lapply(materials,function(m) {
    coef <- vapply(data,function(r) .c_get(r$requirements,m),0)
    list(id=m,lower=NULL,upper=.p_txt(.c_get(stock,m)),unit="material unit",origin=paste("available quantity of",m),terms=terms(coef))
  })
  list(schema_version=1L,model_id="whole-order-allocation-v1",method_id="allocation.optimize",context_id="single-period",
       variables=variables,constraints=rows,objectives=opts)
}

.p_binary_select <- function(model) {
  ids <- vapply(model$variables,"[[","","id")
  n <- length(ids)
  matrix <- matrix(0,0,n)
  rhs <- numeric()
  directions <- character()
  add <- function(c,dir,b) {
    matrix <<- rbind(matrix,c)
    directions <<- c(directions,dir)
    rhs <<- c(rhs,b)
  }
  integers <- function(terms,bound="0") {
    v <- numeric(n+1L)
    for (t in terms) v[match(t$var_id,ids)] <- .p_dec(t$coefficient,FALSE)
    v[n+1L] <- .p_dec(bound,FALSE)
    gcd <- Reduce(.p_gcd,abs(v),init=0)
    if (gcd>0) v <- v/gcd
    .p_check(sum(abs(v)) < 2^43,"ERR_SOLVER_SCALE")
    v
  }
  for (r in model$constraints) {
    co <- integers(r$terms,r$upper)
    add(co[seq_len(n)],"<=",co[n+1L])
  }
  mandatory <- vapply(model$variables,function(r) r$lower=="1",TRUE)
  if (any(mandatory)) add(as.numeric(mandatory),"=",sum(mandatory))
  if (!length(rhs)) add(rep(1,n),"<=",n)
  obtained <- FALSE
  for (obj in model$objectives) {
    cost <- integers(obj$terms)[seq_len(n)]
    if (!any(cost!=0)) next
    fit <- lpSolve::lp("max", cost, matrix, directions, rhs, all.bin=TRUE)
    if (fit$status==2L && !obtained) return(NULL)
    if (fit$status!=0L) return(list(status="NOT_SOLVED",code="ERR_ALLOCATION_SOLVER"))
    chosen <- round(fit$solution)
    check <- drop(matrix %*% chosen)
    .p_check(all(abs(fit$solution-chosen)<1e-6) && all(chosen %in% 0:1) &&
               all(check[directions=="="]==rhs[directions=="="]) && all(check[directions=="<="]<=rhs[directions=="<="]),
             "ERR_SOLUTION_CHECK")
    achieved <- sum(cost*chosen)
    .p_check(abs(achieved-fit$objval)<1e-6,"ERR_SOLUTION_CHECK")
    add(cost,"=",achieved)
    obtained <- TRUE
  }
  list(selected=ids[chosen==1])
}

.p_model_allocate <- function(stock, orders, model) {
  result <- .p_binary_select(model)
  if (is.null(result) || !is.null(result$status)) return(result)
  ids <- vapply(model$variables,"[[","","id")
  selected <- result$selected
  chosen <- as.integer(ids %in% selected)
  tiers <- vapply(orders[ids],"[[",0L,"tier")
  remaining <- stock
  for (r in orders[selected]) for (m in names(r$requirements)) remaining[[m]] <- .c_get(remaining,m)-r$requirements[[m]]
  .p_check(all(unlist(remaining)>=0),"ERR_SOLUTION_CHECK")
  counts <- table(factor(tiers[chosen==1],levels=sort(unique(tiers))))
  list(selected=selected,remaining=remaining,counts=stats::setNames(as.integer(counts),names(counts)),
       margin=.p_limit(sum(vapply(orders[selected],"[[",0,"margin"))))
}
allocation_optimize <- function(supply, orders, model_instance = FALSE, horizon_day=NULL,receipts=NULL,
                                commitments=NULL,protected=NULL,node_limit=NULL,partial_deliveries=NULL) {
  inp <- as.list(environment())
  .p_seed("allocation.optimize", inp, function() {
    .p_check(is.logical(model_instance) && length(model_instance)==1L && !is.na(model_instance))
    .p_check(is.null(horizon_day) || is.null(node_limit),"ERR_ALLOCATION_PROFILE")
    if(!is.null(partial_deliveries)) {
      .p_check(is.null(horizon_day) && is.null(receipts) && is.null(commitments) && is.null(protected),"ERR_ALLOCATION_PROFILE")
      return(.a_split(supply,orders,partial_deliveries,model_instance,node_limit))
    }
    if (!is.null(horizon_day)) return(.pr_dated_portfolio(supply,orders,horizon_day,receipts,commitments,protected,model_instance))
    .p_check(is.null(receipts) && is.null(commitments) && is.null(protected),"ERR_ALLOCATION_PROFILE")
    stock <- .p_map(supply, .p_dec)
    parsed <- lapply(.p_named(orders), function(order) {
      .p_check(is.logical(order$mandatory) && length(order$mandatory) == 1L && !is.na(order$mandatory))
      list(requirements = .p_map(order$requirements, .p_dec), tier = .p_day(order$tier),
           margin = .p_dec(order$margin, FALSE), mandatory = order$mandatory)
    })
    if (!is.null(node_limit)) {
      out <- .p_bounded_portfolio(stock,parsed,node_limit)
      if (model_instance) out["model_instance"] <- list(.p_portfolio_model(stock,parsed))
      return(out)
    }
    model <- if (model_instance || length(parsed)>18L) .p_portfolio_model(stock,parsed)
    choice <- if (length(parsed)>18L) .p_model_allocate(stock,parsed,model) else .p_allocate(stock,parsed)
    .p_check(!is.null(choice), "ERR_HARD_COMMITMENTS_INFEASIBLE")
    if (!is.null(choice$status)) return(choice)
    used <- lapply(names(stock), function(id) .p_txt(stock[[id]] - choice$remaining[[id]]))
    out <- list(status = "OK", selected = as.list(choice$selected), margin = .p_txt(choice$margin),
         used = stats::setNames(used, names(stock)), fulfilled_orders_by_tier = as.list(choice$counts))
    if (model_instance) out["model_instance"] <- list(model)
    out
  })
}

promise_atp <- function(initial_free_qty, protected_qty, promise_day, horizon_day,
                        receipts, commitments, event_order="net_day", opening_basis="net_free",
                        basket=NULL, detail=FALSE) {
  inp <- as.list(environment())
  .p_seed("promise.atp", inp, function() {
    .p_check(is.logical(detail) && length(detail)==1L && !is.na(detail))
    horizon <- .p_day(horizon_day)
    date <- .p_day(promise_day)
    .p_check(horizon<=100000L && date<=horizon,"ERR_HORIZON_LIMIT")
    .p_check(identical(opening_basis,"net_free"),"ERR_OPENING_BASIS")
    .p_check(event_order %in% c("net_day","receipts_first","commitments_first"),"ERR_EVENT_ORDER")
    seen <- character()
    for (r in c(receipts,commitments)) {
      .p_check(.p_day(r$day)<=horizon)
      if (!is.null(r$id)) {
        id <- .p_id(r$id)
        .p_check(!id %in% seen,"ERR_DUPLICATE_MOVEMENT")
        seen <- c(seen,id)
      }
    }
    pool <- function(initial,protected,ins,outs) {
      incoming <- outgoing <- numeric(horizon+1L)
      for (r in ins) {
        i <- r$day+1L
        incoming[i] <- .p_limit(incoming[i]+.p_dec(r$qty))
      }
      for (r in outs) {
        i <- r$day+1L
        included <- r$included_in_opening
        .p_check(is.null(included) || identical(included,TRUE) || identical(included,FALSE),"ERR_OPENING_BASIS")
        qty <- .p_dec(r$qty)
        if (!isTRUE(included)) outgoing[i] <- .p_limit(outgoing[i]+qty)
      }
      balance <- .p_limit(initial+cumsum(incoming-outgoing))
      dispatch <- if (event_order=="commitments_first") balance-incoming else balance
      .p_check(all(dispatch>=0),"ERR_EXISTING_COMMITMENT_SHORTFALL")
      out <- list(max_additional_qty=.p_txt(max(0,min(dispatch[(date:horizon)+1L])-protected)),
           balances=lapply(0:horizon,function(d) list(day=d,qty=.p_txt(balance[d+1L]))))
      if (detail) out$protection_violations <- lapply(which(dispatch<protected),function(i)
        list(day=i-1L,dispatch_qty=.p_txt(dispatch[i]),protected_qty=.p_txt(protected),shortfall=.p_txt(protected-dispatch[i])))
      out
    }
    if (is.null(basket)) return(pool(.p_dec(initial_free_qty),.p_dec(protected_qty),receipts,commitments))
    need <- .p_map(basket,.p_dec)
    .p_check(length(need)>0L && all(unlist(need)>0),"ERR_BASKET_REQUIREMENTS")
    opening <- .p_map(initial_free_qty,.p_dec)
    protect <- .p_map(protected_qty,.p_dec)
    ids <- .p_sort(unique(c(names(need),names(opening),names(protect),
                              vapply(c(receipts,commitments),function(r) .p_id(r$pool),""))))
    pools <- stats::setNames(lapply(ids,function(id) pool(.c_get(opening,id),.c_get(protect,id),
                Filter(function(r) r$pool==id,receipts),Filter(function(r) r$pool==id,commitments))),ids)
    limits <- vapply(names(need),function(id) .p_dec(pools[[id]]$max_additional_qty)%/%need[[id]],0)
    count <- min(limits)
    list(max_additional_qty=format(count,scientific=FALSE,trim=TRUE),per_pool=pools,
         limiting_pools=as.list(.p_sort(names(limits)[limits==count])))
  })
}

.p_path_before <- function(a, b) {
  n <- min(length(a), length(b))
  idx <- which(a[seq_len(n)] != b[seq_len(n)])
  if (!length(idx)) return(length(a) < length(b))
  i <- idx[1L]
  identical(.p_sort(c(a[i], b[i]))[1L], a[i])
}

project_critical_path <- function(jobs, deadline = NULL, detail = FALSE, working_dates = NULL) {
  inputs <- as.list(environment())
  .p_seed("project.critical_path", inputs, function() {
    tasks <- .p_named(jobs)
    .p_check(is.logical(detail) && length(detail) == 1L && !is.na(detail))
    due <- if (!is.null(deadline)) .p_day(deadline)
    preds <- lapply(tasks, function(t) vapply(t$predecessors, .p_id, ""))
    .p_check(all(unlist(preds, use.names = FALSE) %in% names(tasks)), "ERR_UNKNOWN_PREDECESSOR")
    lags <- lapply(names(tasks),function(id) {
      lag <- tasks[[id]]$lags
      .p_check(is.null(lag) || (is.list(lag) || is.numeric(lag)) &&
               (length(lag)==0L || !is.null(names(lag)) && all(names(lag) %in% preds[[id]])),
               "ERR_PRECEDENCE_LAG")
      stats::setNames(vapply(preds[[id]],function(p) if(p %in% names(lag)) as.numeric(.p_day(lag[[p]])) else 0,0,
             USE.NAMES=FALSE), preds[[id]])
    })
    names(lags) <- names(tasks)
    order <- .p_topology(preds, "ERR_PROJECT_CYCLE")
    children <- stats::setNames(vector("list", length(tasks)), names(tasks))
    starts <- paths <- ends <- stats::setNames(list(), character())
    for (id in order) {
      parents <- preds[[id]]
      .p_check(!anyDuplicated(parents))
      for (p in parents) children[[p]] <- c(children[[p]], id)
      starts[[id]] <- max(c(0, unlist(ends[parents], use.names = FALSE) + lags[[id]]))
      best <- NULL
      for (p in parents) {
        candidate <- c(paths[[p]], id)
        if (ends[[p]] + lags[[id]][[p]] == starts[[id]] && (is.null(best) || .p_path_before(candidate,best))) best <- candidate
      }
      paths[[id]] <- if (is.null(best)) id else best
      ends[[id]] <- .p_limit(starts[[id]] + as.numeric(.p_day(tasks[[id]]$duration)))
    }
    terminals <- names(tasks)[lengths(children) == 0L]
    finish <- max(c(0,unlist(ends, use.names = FALSE)))
    path <- NULL
    for (id in terminals) if (ends[[id]] == finish && (is.null(path) || .p_path_before(paths[[id]], path)))
      path <- paths[[id]]
    result <- list(status = "OK", finish_day = finish, earliest_start = starts, critical_path = as.list(path))
    if (detail || !is.null(due)) {
      backward <- function(bound) {
        latest <- stats::setNames(list(),character())
        for (k in rev(order)) {
          kids <- children[[k]]
          until <- if (length(kids)) min(vapply(kids,function(child) latest[[child]]-lags[[child]][[k]],0)) else bound
          latest[[k]] <- until - tasks[[k]]$duration
        }
        latest
      }
      slack <- function(latest) lapply(stats::setNames(as.list(names(tasks)),names(tasks)),
                                     function(k) latest[[k]]-starts[[k]])
      latest <- backward(finish)
      float <- slack(latest)
      edges <- list()
      critical <- stats::setNames(vector("list",length(tasks)),names(tasks))
      for (k in .p_sort(names(tasks))) if (float[[k]]==0) for (child in .p_sort(children[[k]])) {
        if (float[[child]]==0 && ends[[k]]+lags[[child]][[k]]==starts[[child]]) {
          edges[[length(edges)+1L]] <- list(k,child)
          critical[[k]] <- c(critical[[k]], child)
        }
      }
      allpaths <- list()
      visit <- function(id, prefix) {
        prefix <- c(prefix,id)
        if (id %in% terminals) allpaths[[length(allpaths)+1L]] <<- as.list(prefix)
        for (child in critical[[id]]) visit(child,prefix)
      }
      for (k in .p_sort(names(tasks)[lengths(preds)==0L])) if (float[[k]]==0) visit(k,character())
      required <- if (!is.null(due)) backward(due)
      finish_at <- function(start) lapply(stats::setNames(as.list(names(tasks)),names(tasks)),
                                          function(k) start[[k]]+tasks[[k]]$duration)
      result <- c(result,list(earliest_finish=ends,latest_finish=finish_at(latest),
                              deadline_latest_finish=if(!is.null(due)) finish_at(required),
                              latest_start=latest,slack=float,critical_edges=edges,critical_paths=allpaths,
                              deadline_latest_start=required,deadline_slack=if(!is.null(due)) slack(required)))
    }
    if (!is.null(working_dates)) {
      dates <- vapply(working_dates,function(d) as.character(.scm_day(d)),"",USE.NAMES=FALSE)
      .p_check(length(dates)>finish && !is.unsorted(as.Date(dates),strictly=TRUE),"ERR_PROJECT_CALENDAR")
      activities <- lapply(names(tasks),function(k) list(start_date=dates[starts[[k]]+1],
        finish_boundary=dates[ends[[k]]+1],last_work_date=if(tasks[[k]]$duration>0) dates[ends[[k]]] else NULL))
      names(activities) <- names(tasks)
      result$calendar <- list(start_date=dates[1],finish_boundary=dates[finish+1],activities=activities)
    }
    result
  }, units = "workday", limits = "Precedence dates assume unlimited renewable resources.")
}

schedule_capacity_check <- function(capacity, jobs, resource_skills=NULL) {
  .p_seed("schedule.capacity_check", list(capacity=capacity,jobs=jobs,resource_skills=resource_skills),function() {
    if (is.list(capacity) || !is.null(names(capacity))) return(.c_check_intervals(capacity,jobs,resource_skills))
    .p_check(is.null(resource_skills) && !any(vapply(jobs,function(job) "required_skills" %in% names(job),FALSE)))
    cap <- .p_dec(capacity)
    loads <- numeric()
    for (job in .p_named(jobs)) {
      start <- .p_day(job$start)
      duration <- .p_day(job$duration)
      demand <- .p_dec(job$load)
      end <- as.double(start) + duration
      .p_check(end <= 100000, "ERR_HORIZON_LIMIT")
      if (length(loads) < end) loads <- c(loads, numeric(end - length(loads)))
      if (!duration) next
      days <- seq.int(start + 1L, end)
      loads[days] <- .p_limit(loads[days] + demand)
    }
    violation <- which(loads > cap) - 1L
    out <- list(status = if (length(violation)) "VIOLATION" else "OK",
                loads = lapply(seq_along(loads), function(i) list(day = i - 1L, load = .p_txt(loads[i]))),
                violating_days = as.list(violation))
    out$code <- if (length(violation)) "CAPACITY_EXCEEDED" else "CAPACITY_FEASIBLE"
    out
  })
}

economics_recovery_compare <- function(delay_days, daily_penalty, options, penalty_cap = NULL,economic_boundary=NULL) {
  inputs <- as.list(environment())
  .p_seed("economics.recovery_compare", inputs, function() {
    delay <- .p_day(delay_days)
    rate <- .p_dec(daily_penalty)
    cap <- if (is.null(penalty_cap)) Inf else .p_dec(penalty_cap)
    penalty <- function(days) .p_limit(min(cap, days * rate))
    initial <- penalty(delay)
    actions <- .p_named(options)
    .p_check(!"NONE" %in% names(actions), "ERR_DUPLICATE_ID")
    required <- if (is.null(economic_boundary$required_qty)) .q(1) else .q_nonnegative(economic_boundary$required_qty)
    .p_check(required[1]>0)
    holds <- list()
    late <- function(option) {
      plan <- option$plan
      if (is.null(plan)) return(max(0,delay-.p_day(option$saved_days)))
      finish <- NULL
      if ("deliveries" %in% names(plan)) {
        events <- .p_named(plan$deliveries)
        days <- vapply(events,function(e) .p_day(e$day),0L)
        total <- .q(0)
        for (e in events[order(days,names(events),method="radix")]) {
          total <- .q_plus(total,.q_nonnegative(e$qty))
          if (is.null(finish) && .q_cmp(total,required)>=0) finish <- e$day
        }
      } else if (.q_cmp(.q_nonnegative(plan$fulfilled_qty),required)>=0) finish <- .p_day(plan$finish)
      if (!is.null(finish)) max(0,finish-.p_day(plan$due))
    }
    actions[["NONE"]] <- list(id = "NONE", saved_days = 0L, additional_cost = 0)
    ids <- .p_sort(names(actions))
    eligible <- vapply(actions[ids], function(action) {
      if (!"qualified" %in% names(action)) return(TRUE)
      .p_check(is.null(action$qualified) || .ec_bool(action$qualified))
      isTRUE(action$qualified)
    }, FALSE)
    excluded <- ids[!eligible]
    ids <- ids[eligible]
    delays <- list()
    for (id in ids) {
      action <- actions[[id]]
      approval <- action$approval_granted
      .p_check(is.null(approval) || .ec_bool(approval))
      exceeds <- !is.null(action$approval_limit) && .p_dec(action$additional_cost)>.p_dec(action$approval_limit)
      if (identical(approval,FALSE)) holds[[id]] <- "APPROVAL_REFUSED"
      else if (is.null(approval) && (exceeds || "approval_granted" %in% names(action))) holds[[id]] <- "APPROVAL_OUTSTANDING"
      else {
        d <- late(action)
        if (is.null(d)) holds[[id]] <- "FULFILLMENT_UNPROVEN" else delays[[id]] <- d
      }
    }
    ids <- setdiff(ids,names(holds))
    dates <- unlist(lapply(actions[ids],function(a) if(!is.null(a$plan)) .p_day(a$plan$due)))
    if (!is.null(economic_boundary$due)) dates <- c(dates,.p_day(economic_boundary$due))
    dates <- unique(dates)
    .p_check(length(dates)<=1L,"ERR_RECOVERY_BOUNDARY")
    if (!is.null(economic_boundary$baseline_finish)) .p_check(length(dates)==1L &&
        max(0,.p_day(economic_boundary$baseline_finish)-dates)==delay,"ERR_RECOVERY_BOUNDARY")
    excluded <- .p_sort(c(excluded,names(holds)))
    best <- "NONE"
    cost <- initial
    out <- lapply(ids, function(id) {
      option <- actions[[id]]
      remaining <- penalty(delays[[id]])
      total <- .p_limit(.p_dec(option$additional_cost) + remaining)
      if (total < cost) { cost <<- total; best <<- id }
      list(id = id, remaining_penalty = .p_txt(remaining), total_cost = .p_txt(total),
           improvement = .p_txt(initial - total))
    })
    result <- list(status = "OK", best = best, baseline_penalty = .p_txt(initial), options = out)
    if (length(holds)) result$holds <- holds
    if (length(excluded)) result$excluded <- as.list(excluded)
    result
  })
}
