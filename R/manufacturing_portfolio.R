# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.mf_bills <- function(edges, materials) {
  by_revision <- list()
  for (edge in edges) {
    rev <- .p_id(edge$revision)
    a <- .p_id(edge$parent)
    b <- .p_id(edge$child)
    .p_check(a %in% materials && b %in% materials)
    factor <- .q_nonnegative(edge$units_per_parent)
    yield <- .q_nonnegative(edge$yield_ratio)
    .p_check(factor[1] > 0 && yield[1] > 0 && yield[1] <= yield[2])
    .p_check(is.null(by_revision[[rev]][[a]][[b]]), "ERR_DUPLICATE_ID")
    by_revision[[rev]][[a]][[b]] <- .q_div(factor, yield)
  }
  lapply(by_revision, function(tree) {
    pairs <- unlist(lapply(names(tree), function(a) {
      lapply(names(tree[[a]]), function(b) list(parent=a, child=b))
    }), recursive=FALSE)
    list(tree=tree, order=.p_edges(unname(pairs), FALSE)$order)
  })
}

.mf_kit <- function(graph, material) {
  net <- stats::setNames(list(.q(1)),material)
  parts <- list()
  for (m in unique(c(graph$order,material))) {
    q <- net[[m]]
    if (is.null(q)) next
    children <- graph$tree[[m]]
    if (!length(children)) parts[[m]] <- q
    for (k in names(children)) {
      amt <- .q_mul(q,children[[k]])
      net[[k]] <- if(is.null(net[[k]])) amt else .q_plus(net[[k]],amt)
    }
  }
  parts[.p_sort(names(parts))]
}

.mf_ceil <- function(q) unname(q[1L] %/% q[2L] + as.integer(q[1L] %% q[2L] > 0))
.mf_text <- function(n) sprintf("%.0f",n)

# The relaxation ignores competition for start dates and groups equal bills.
.mf_stock_selection <- function(pool, needs, stock) {
  if (!length(pool)) return(character())
  groups <- bills <- list()
  for (id in pool) {
    pos <- which(vapply(bills,identical,logical(1),y=needs[[id]]))
    if (!length(pos)) {
      pos <- length(bills)+1L
      bills[[pos]] <- needs[[id]]
    }
    groups[[pos]] <- c(if (pos <= length(groups)) groups[[pos]], id)
  }
  upper <- lengths(groups)
  rows <- list()
  rhs <- numeric()
  for (m in names(stock)) {
    coefs <- vapply(bills,function(line) if(is.null(line[[m]])) 0 else line[[m]],0)
    if (sum(coefs*upper) <= stock[[m]]) next
    j <- which(vapply(rows,identical,logical(1),y=coefs))
    if (length(j)) rhs[j] <- min(rhs[j],stock[[m]]) else {
      rows[[length(rows)+1L]] <- coefs
      rhs <- c(rhs,stock[[m]])
    }
  }
  if (!length(rows)) return(pool)
  n <- length(groups)
  matrix <- rbind(do.call(rbind,rows),diag(n))
  rhs <- c(rhs,upper)
  sol <- .c_lex_milp(rep(-1,n),matrix,rep("<=",length(rhs)),rhs,integer(),seq_len(n),
                      rev(seq_len(n)),"ERR_MANUFACTURING_INFEASIBLE")
  if (!is.null(sol$status)) .wf_stop(sol$status,list(code=sol$code))
  counts <- sol$solution
  .p_check(all(counts >= 0) && all(matrix %*% counts <= rhs),"ERR_SOLUTION_CHECK")
  unlist(Map(function(g,n) g[seq_len(n)],groups,counts),use.names=FALSE)
}

.mf_dated_supply <- function(world,materials,stock,horizon) {
  known <- if (is.null(world$known_at)) 0L else .p_day(world$known_at)
  suppliers <- .p_named(if (is.null(world$suppliers)) list() else world$suppliers)
  qualified <- list()
  for (r in world$qualified_sources) {
    m <- .p_id(r$material_id)
    .p_check(!m %in% names(qualified),"ERR_DUPLICATE_SOURCE_LIST")
    qualified[[m]] <- vapply(r$suppliers,.p_id,"")
  }
  holds <- list()
  for (h in .p_named(if (is.null(world$supplier_holds)) list() else world$supplier_holds)) {
    supplier <- .p_id(h$supplier)
    lo <- .p_day(h$start)
    hi <- .p_day(h$end)
    .p_check(lo<hi,"ERR_SUPPLIER_HOLD")
    if (.p_day(h$known_day)<=known)
      holds[[supplier]] <- rbind(holds[[supplier]],c(lo,hi))
  }
  receipts <- stats::setNames(list(),character())
  changes <- list()
  rows <- .p_named(if (is.null(world$component_receipts)) list() else world$component_receipts)
  for (id in .p_sort(names(rows))) {
    row <- rows[[id]]
    m <- .p_id(row$material)
    supplier <- .p_id(row$supplier)
    .p_check(m %in% materials,"ERR_RECEIPT_MATERIAL")
    t <- due <- .p_day(row$day)
    q <- .p_day(row$qty)
    .p_check(q>0,"ERR_RECEIPT_QUANTITY")
    if (.p_day(row$known_day)>known) next
    .p_check(!m %in% names(qualified) || supplier %in% qualified[[m]],"ERR_UNQUALIFIED_SUPPLIER")
    route <- character()
    node <- supplier
    while (!is.null(node)) {
      .p_check(!node %in% route,"ERR_SUPPLIER_CYCLE")
      route <- c(route,.p_id(node))
      node <- suppliers[[node]]$upstream
    }
    h <- do.call(rbind,holds[intersect(route,names(holds))])
    if (!is.null(h)) for (i in order(h[,1],h[,2])) {
      if (h[i,1]<=t && t<h[i,2]) t <- h[i,2]
    }
    receipts[[id]] <- list(material=m,supplier=supplier,promised_day=due,arrival_day=t,qty=q)
    if (t<horizon) {
      if (is.null(changes[[m]])) changes[[m]] <- numeric(horizon)
      changes[[m]][t+1L] <- changes[[m]][t+1L]+q
    }
  }
  limits <- list()
  for (m in names(changes)) {
    q <- if (is.null(stock[[m]])) 0 else as.double(stock[[m]])
    for (i in which(changes[[m]]>0)) {
      if (i>1L) limits[[length(limits)+1L]] <- list(material=m,cut=i-1L,cap=q)
      q <- q+changes[[m]][i]
    }
    stock[[m]] <- q
  }
  list(stock=stock,limits=limits,receipts=receipts)
}

.mf_joint <- function(orders,dates,need_at,stock,available,limits) {
  ids <- rep(names(dates),lengths(dates))
  times <- unlist(dates,use.names=FALSE)
  candidates <- seq_along(ids)
  chosen_ids <- unique(ids)
  part_ids <- names(stock)
  resource_ids <- names(available)
  horizon <- length(available[[1L]])
  n <- length(chosen_ids)+length(part_ids)
  rows <- matrix(0, nrow=n+length(resource_ids)*horizon, ncol=length(ids))
  rhs <- c(rep(1,length(chosen_ids)),unlist(stock,use.names=FALSE),unlist(available,use.names=FALSE))
  for (j in candidates) {
    id <- ids[j]
    t <- times[j]
    op <- orders[[id]]
    rows[match(id,chosen_ids),j] <- 1
    parts <- need_at(id,t)
    rows[length(chosen_ids)+match(names(parts),part_ids),j] <- unlist(parts,use.names=FALSE)
    rows[n+(match(op$assembly,resource_ids)-1L)*horizon+t+1L,j] <- op$qty
    rows[n+(match(op$inspection,resource_ids)-1L)*horizon+t+2L,j] <- op$qty
  }
  if (length(limits)) {
    extra <- matrix(0,nrow=length(limits),ncol=length(ids))
    for (i in seq_along(limits)) {
      limit <- limits[[i]]
      for (j in which(times<limit$cut)) {
        q <- need_at(ids[j],times[j])[[limit$material]]
        if (!is.null(q)) extra[i,j] <- q
      }
    }
    rows <- rbind(rows,extra)
    rhs <- c(rhs,vapply(limits,"[[",0,"cap"))
  }
  binding <- rowSums(rows)>rhs
  sol <- .c_lex_milp(rep(-1,length(ids)),rows[binding,,drop=FALSE],rep("<=",sum(binding)),rhs[binding],
                      candidates,integer(),rev(candidates),"ERR_MANUFACTURING_INFEASIBLE")
  if (!is.null(sol$status)) .wf_stop(sol$status,list(code=sol$code))
  .p_check(all(rows %*% sol$solution<=rhs),"ERR_SOLUTION_CHECK")
  used <- which(sol$solution==1)
  stats::setNames(as.list(times[used]),ids[used])
}

.mf_portfolio <- function(world) {
  horizon <- .p_day(world$horizon)
  .p_check(horizon > 0L && (is.null(world$time_unit) || identical(world$time_unit,"day")) &&
           (is.null(world$quantity_unit) || identical(world$quantity_unit,"PCS")))
  scope <- if(is.null(world$rounding_scope)) "order" else .p_id(world$rounding_scope)
  .p_check(scope %in% c("order","kit"),"ERR_ROUNDING_SCOPE")
  .p_check(all(c("materials","bom_edges","component_stock","orders","resources") %in% names(world)))
  master <- .p_named(world$materials)
  .p_check(all(vapply(master,function(m) is.null(m$uom) || identical(m$uom,"PCS"),TRUE)))
  materials <- names(master)
  orders <- .p_named(world$orders)
  changes <- if(is.null(world$order_revisions)) list() else .p_named(world$order_revisions)
  at <- if(is.null(world$valid_at)) 0L else .p_day(world$valid_at)
  cut <- if(is.null(world$known_at)) 0L else .p_day(world$known_at)
  future <- list()
  for (id in names(orders)) orders[[id]]$release <- max(at,if(is.null(orders[[id]]$release)) 0L else .p_day(orders[[id]]$release))
  if (length(changes)) {
    target <- vapply(changes,function(r) .p_id(r$order),"")
    valid <- vapply(changes,function(r) .p_day(r$valid_from),0L)
    known <- vapply(changes,function(r) .p_day(r$known_from),0L)
    version <- vapply(changes,function(r) .p_id(r$revision),"")
    .p_check(all(target %in% names(orders)),"ERR_ORDER_REVISION")
    .p_check(!anyDuplicated(data.frame(target,valid,known)),"ERR_DUPLICATE_REVISION")
    for (i in order(valid,known)) if (known[i]<=cut) {
      id <- target[i]
      if (valid[i]<=at) orders[[id]]$revision <- unname(version[i])
      else future[[id]] <- c(future[[id]],list(list(day=valid[i],revision=unname(version[i]))))
    }
  }
  resources <- .p_named(world$resources)
  stock <- .p_map(world$component_stock,.p_day)
  .p_check(all(names(stock) %in% materials))
  dated <- .mf_dated_supply(world,materials,stock,horizon)
  stock <- dated$stock
  graph <- .mf_bills(world$bom_edges,materials)
  capacities <- lapply(resources,function(r) {
    .p_check(.p_id(r$stage) %in% c("assembly","inspection"))
    raw <- r$kit_capacity_per_day
    if (is.numeric(raw) && length(raw)==1L) return(rep(.p_day(raw),horizon))
    .p_check(length(raw)==horizon)
    vapply(raw,.p_day,integer(1),USE.NAMES=FALSE)
  })
  available <- capacities
  bookings <- if(is.null(world$resource_bookings)) list() else .p_named(world$resource_bookings)
  for (line in bookings) {
    r <- .p_id(line$resource)
    t <- .p_day(line$day)+1L
    n <- .p_day(line$qty)
    .p_check(r %in% names(resources) && t <= horizon && n <= available[[r]][t],"ERR_RESOURCE_BOOKING")
    available[[r]][t] <- available[[r]][t]-n
  }
  empty <- stats::setNames(list(),character())
  exact <- per_kit <- dates <- needs <- amounts <- empty
  revision_at <- function(id,t) {
    rev <- orders[[id]]$revision
    for (change in future[[id]]) {
      if (change$day>t) break
      rev <- change$revision
    }
    rev
  }
  need_at <- function(id,t) amounts[[id]][[revision_at(id,t)]]
  for (id in .p_sort(names(orders))) {
    op <- orders[[id]]
    rev <- .p_id(op$revision)
    m <- .p_id(op$material_id)
    .p_check(m %in% materials && (!length(graph) || rev %in% names(graph)))
    n <- .p_day(op$qty)
    for (v in unique(c(rev,vapply(future[[id]],"[[","","revision")))) {
      .p_check(!length(graph) || v %in% names(graph),"ERR_ORDER_REVISION")
      if (is.null(exact[[v]][[m]])) {
        exact[[v]][[m]] <- .mf_kit(graph[[v]],m)
        per_kit[[v]][[m]] <- lapply(exact[[v]][[m]],function(q) .mf_text(.mf_ceil(q)))
      }
      amounts[[id]][[v]] <- lapply(exact[[v]][[m]],function(q) {
        if (scope=="kit") .p_limit(.mf_ceil(q)*as.double(n)) else .mf_ceil(.q_mul(q,.q(n)))
      })
    }
    a <- .p_id(op$assembly)
    b <- .p_id(op$inspection)
    .p_check(n > 0 && a %in% names(resources) && b %in% names(resources) &&
             resources[[a]]$stage=="assembly" && resources[[b]]$stage=="inspection")
    release <- if(is.null(op$release)) 0L else .p_day(op$release)
    latest <- min(horizon,.p_day(op$due))-2L
    needs[[id]] <- amounts[[id]][[rev]]
    if (release > latest) next
    options <- seq.int(release,latest)
    valid <- options[available[[a]][options+1L] >= n & available[[b]][options+2L] >= n]
    valid <- valid[vapply(valid,function(t) {
      need <- need_at(id,t)
      all(vapply(names(need),function(k) !is.null(stock[[k]]) && need[[k]]<=stock[[k]],TRUE))
    },TRUE)]
    if (length(valid)) dates[[id]] <- valid
  }
  chosen <- if(length(future)) names(dates) else .mf_stock_selection(names(dates),needs,stock)
  starts <- empty
  residual <- available
  prior <- numeric(length(dated$limits))
  proof <- "material_bound_attained"
  if (length(future) && length(dates)) {
    starts <- .mf_joint(orders,dates,need_at,stock,available,dated$limits)
    proof <- "time_indexed_integer"
  }
  if (!length(future)) for (id in chosen[order(vapply(orders[chosen],"[[",0,"due"),chosen,method="radix")]) {
    op <- orders[[id]]
    ts <- dates[[id]]
    fits <- which(residual[[op$assembly]][ts+1L]>=op$qty & residual[[op$inspection]][ts+2L]>=op$qty)
    for (i in seq_along(dated$limits)) {
      l <- dated$limits[[i]]
      q <- needs[[id]][[l$material]]
      if (!is.null(q) && prior[i]+q>l$cap) fits <- fits[ts[fits]>=l$cut]
    }
    if (!length(fits)) {
      starts <- .mf_joint(orders,dates,need_at,stock,available,dated$limits)
      proof <- "time_indexed_integer"
      break
    }
    t <- ts[fits[1L]]
    for (i in seq_along(dated$limits)) {
      l <- dated$limits[[i]]
      q <- needs[[id]][[l$material]]
      if (!is.null(q) && t<l$cut) prior[i] <- prior[i]+q
    }
    starts[[id]] <- t
    residual[[op$assembly]][t+1L] <- residual[[op$assembly]][t+1L]-op$qty
    residual[[op$inspection]][t+2L] <- residual[[op$inspection]][t+2L]-op$qty
  }
  remaining <- stock
  plan <- empty
  use <- lapply(available,function(x) numeric(horizon))
  withdrawn <- vector("list",horizon)
  for (id in .p_sort(names(starts))) {
    op <- orders[[id]]
    t <- starts[[id]]
    .p_check(t %in% dates[[id]],"ERR_SOLUTION_CHECK")
    need <- need_at(id,t)
    for (m in names(need)) {
      q <- need[[m]]
      remaining[[m]] <- remaining[[m]]-q
      .p_check(remaining[[m]]>=0,"ERR_SOLUTION_CHECK")
      prior <- withdrawn[[t+1L]][[m]]
      withdrawn[[t+1L]][[m]] <- sum(prior,q)
    }
    use[[op$assembly]][t+1L] <- use[[op$assembly]][t+1L]+op$qty
    use[[op$inspection]][t+2L] <- use[[op$inspection]][t+2L]+op$qty
    plan[[id]] <- list(assembly=op$assembly,inspection=op$inspection,qty=op$qty,
                       assembly_day=t,inspection_day=t+1L,finish_day=t+2L,
                       requirements=lapply(need,.mf_text))
    if ("order_revisions" %in% names(world)) plan[[id]]$revision <- revision_at(id,t)
  }
  usage <- withdrawals <- list()
  for (r in .p_sort(names(resources))) {
    booked <- capacities[[r]]-available[[r]]
    .p_check(all(use[[r]] <= available[[r]]),"ERR_SOLUTION_CHECK")
    for (d in which(booked+use[[r]] > 0))
      usage[[length(usage)+1L]] <- list(resource=r,day=d-1L,booked=booked[d],scheduled=use[[r]][d],capacity=capacities[[r]][d])
  }
  for (d in which(lengths(withdrawn)>0)) for (m in .p_sort(names(withdrawn[[d]])))
    withdrawals[[length(withdrawals)+1L]] <- list(day=d-1L,material=m,qty=.mf_text(withdrawn[[d]][[m]]))
  for (l in dated$limits) {
    used <- sum(vapply(withdrawn[seq_len(l$cut)],function(by_material)
      sum(by_material[[l$material]]),0))
    .p_check(used<=l$cap,"ERR_SOLUTION_CHECK")
  }
  result <- list(on_time_orders=length(plan),completed_orders=length(plan),schedule=plan,per_kit=per_kit,
       remaining_stock=lapply(remaining,.mf_text),resource_usage=usage,withdrawals=withdrawals,
       selected_orders=as.list(.p_sort(names(plan))),unselected_orders=as.list(.p_sort(setdiff(names(orders),names(plan)))),
       rounding_scope=scope,proof=list(material_upper_bound=length(chosen),optimality_bound=length(plan),method=proof))
  if ("compare_rules" %in% names(world)) .p_check(.ec_bool(world$compare_rules))
  if (isTRUE(world$compare_rules))
    result$baselines <- list(finite_edd=.mf_priority(orders,need_at,stock,dated$limits,available,horizon,TRUE),
                             uncapacitated_mrp=.mf_priority(orders,need_at,stock,dated$limits,available,horizon,FALSE))
  if ("order_revisions" %in% names(world)) result$applied_revisions <- lapply(orders,"[[","revision")
  if ("component_receipts" %in% names(world)) result$component_receipts <- dated$receipts
  result
}
