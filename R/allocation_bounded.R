# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.p_bounded_portfolio <- function(stock, orders, limit) {
  limit <- .p_day(limit)
  ids <- .p_sort(names(orders))
  tiers <- as.character(sort(unique(vapply(orders,"[[",0L,"tier"))))
  counts <- stats::setNames(integer(length(tiers)),tiers)
  stack <- list(list(i=1L, remaining=stock, chosen=character(), counts=counts, margin=0))
  best <- NULL
  visited <- 0
  fits <- function(need, remaining)
    all(vapply(names(need),function(k) need[[k]] <= .c_get(remaining,k),TRUE))
  while (length(stack) && visited < limit) {
    last <- length(stack)
    node <- stack[[last]]
    stack[[last]] <- NULL
    visited <- visited + 1
    if (node$i > length(ids)) {
      score <- c(node$counts,node$margin)
      if (is.null(best) || .p_score_wins(score,best$score)) {
        node$score <- score
        best <- node
      }
      next
    }
    id <- ids[node$i]
    order <- orders[[id]]
    node$i <- node$i + 1L
    if (!order$mandatory) stack[[length(stack)+1L]] <- node
    if (fits(order$requirements,node$remaining)) {
      for (k in names(order$requirements))
        node$remaining[[k]] <- .c_get(node$remaining,k) - order$requirements[[k]]
      t <- as.character(order$tier)
      node$counts[t] <- node$counts[t] + 1L
      node$margin <- .p_limit(node$margin + order$margin)
      node$chosen <- c(node$chosen,id)
      stack[[length(stack)+1L]] <- node
    }
  }
  upper <- best$score
  for (node in stack) {
    possible <- TRUE
    if (node$i <= length(ids)) for (i in seq.int(node$i,length(ids))) {
      row <- orders[[ids[i]]]
      if (!fits(row$requirements,node$remaining)) {
        if (row$mandatory) {possible <- FALSE; break}
        next
      }
      t <- as.character(row$tier)
      node$counts[t] <- node$counts[t] + 1L
      node$margin <- .p_limit(node$margin + if (row$mandatory) row$margin else max(0,row$margin))
    }
    score <- c(node$counts,node$margin)
    if (possible && .p_score_wins(score,upper)) upper <- score
  }
  out <- list(visited_nodes=visited, search_exhausted=!length(stack))
  if (!is.null(upper)) out$upper_bound <- list(counts=as.list(upper[tiers]),margin=.p_txt(upper[[length(upper)]]))
  if (is.null(best)) {
    if (is.null(upper)) return(c(out,list(status="ERROR",code="ERR_HARD_COMMITMENTS_INFEASIBLE")))
    return(c(out,list(status="NOT_SOLVED",code="ERR_NO_INCUMBENT")))
  }
  out$selected <- as.list(best$chosen)
  out$margin <- .p_txt(best$margin)
  out$used <- stats::setNames(lapply(names(stock),function(k) .p_txt(stock[[k]]-best$remaining[[k]])),names(stock))
  out$fulfilled_orders_by_tier <- as.list(best$counts)
  if (length(stack)) return(c(out,list(status="FEASIBLE",code="ERR_SEARCH_LIMIT")))
  out
}
