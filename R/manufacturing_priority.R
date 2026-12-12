# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.mf_priority <- function(orders,need_at,stock,limits,available,horizon,finite) {
  remaining <- stock
  starts <- stats::setNames(list(),character())
  usage <- lapply(available,function(x) numeric(length(x)))
  prior <- numeric(length(limits))
  on_time <- 0L
  ids <- .p_sort(names(orders))
  for (id in ids[order(vapply(orders[ids],"[[",0,"due"),method="radix")]) {
    row <- orders[[id]]
    release <- if (is.null(row$release)) 0L else row$release
    if (release>horizon-2L) next
    for (t in seq.int(release,horizon-2L)) {
      need <- need_at(id,t)
      if (any(vapply(names(need),function(m) is.null(remaining[[m]]) || remaining[[m]]<need[[m]],TRUE))) next
      a <- row$assembly
      b <- row$inspection
      if (finite && (usage[[a]][t+1L]+row$qty>available[[a]][t+1L] ||
                     usage[[b]][t+2L]+row$qty>available[[b]][t+2L])) next
      debit <- vapply(limits,function(l) {
        q <- need[[l$material]]
        if (t<l$cut && !is.null(q)) q else 0
      },0)
      if (any(prior+debit>vapply(limits,"[[",0,"cap"))) next
      prior <- prior+debit
      for (m in names(need)) remaining[[m]] <- remaining[[m]]-need[[m]]
      usage[[a]][t+1L] <- usage[[a]][t+1L]+row$qty
      usage[[b]][t+2L] <- usage[[b]][t+2L]+row$qty
      starts[[id]] <- t
      on_time <- on_time+as.integer(t+2L<=row$due)
      break
    }
  }
  overload <- sum(vapply(names(usage),function(r) sum(usage[[r]]>available[[r]]),0))
  list(complete_orders=length(starts),on_time_orders=on_time,assembly_days=starts,
       overloaded_resource_days=overload,remaining_stock=lapply(remaining,.mf_text))
}
