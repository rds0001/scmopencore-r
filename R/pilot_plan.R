# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.p_stages <- c("ASSEMBLY", "TEST", "INSTALL")
.p_stage_caps <- c("assembly_kit_capacity_per_day", "test_kit_capacity_per_day",
                   "installation_kit_capacity_per_day")

.p_snapshot <- function(x) {
  .p_check(is.list(x))
  horizon <- .p_day(x$time_basis$horizon_day)
  .p_check(horizon <= 366L, "ERR_HORIZON_LIMIT")
  stages <- unlist(x$execution_contract$stages, use.names = FALSE)
  .p_check(identical(stages, .p_stages), "ERR_EXECUTION_PROFILE")
  .p_check(isTRUE(x$execution_contract$all_projects_eventually_delivered) &&
             identical(x$execution_contract$revenue_loss_on_delay, FALSE), "ERR_EXECUTION_PROFILE")
  materials <- names(.p_named(x$materials))
  graph <- .p_edges(x$bom$edges)
  root <- .p_id(x$bom$root)
  .p_check(all(c(root, graph$order) %in% materials), "ERR_UNKNOWN_MATERIAL")
  projects <- lapply(.p_named(x$projects), function(row) {
    kits <- .p_dec(row$kits)
    .p_check(kits > 0 && kits %% 1e6 == 0)
    list(id = row$id, kits = kits, margin = .p_dec(row$base_margin, FALSE),
         tier = .p_day(row$tier), requirements = .p_bom(root, kits, graph),
         mandatory = FALSE, due = .p_day(row$due_finish_day), rate = .p_dec(row$daily_penalty))
  })
  .p_check(length(projects) > 0L && length(projects) <= 18L, "ERR_ENUMERATION_LIMIT")
  total <- .p_limit(sum(vapply(projects, "[[", 0, "kits")))
  requirements <- .p_bom(root, total, graph)
  stock <- .p_map(x$inventory_at_day0, .p_dec)
  .p_check(all(names(stock) %in% materials), "ERR_UNKNOWN_MATERIAL")
  for (m in setdiff(names(requirements), names(stock))) stock[[m]] <- 0
  known <- if (is.null(x$known_day)) 0 else .p_day(x$known_day)
  receipts <- lapply(.p_named(x$receipts_baseline), function(row) {
    .p_check(.p_id(row$material) %in% materials, "ERR_UNKNOWN_MATERIAL")
    arrival <- .p_day(row$arrival_day)
    posted <- FALSE
    if (any(c("actual_day","actual_known_day") %in% names(row))) {
      actual <- .p_day(row$actual_day)
      recorded <- .p_day(row$actual_known_day)
      .p_check(recorded >= actual)
      posted <- recorded <= known
      if (posted) arrival <- actual
    }
    list(material = row$material, qty = .p_dec(row$qty), day = arrival, posted = posted)
  })
  r <- x$resource_contract
  days <- vapply(r$available_days, .p_day, 0L)
  .p_check(!anyDuplicated(days))
  capacities <- stats::setNames(vapply(.p_stage_caps, function(k) .p_dec(r[[k]]), 0), .p_stages)
  duration <- .p_day(r$stage_duration_days)
  .p_check(duration >= 1L)
  prereq <- lapply(.p_named(x$nonmaterial_prerequisites), function(row) {
    list(ready = if (!is.null(row$ready_day)) .p_day(row$ready_day),
         through = if (is.null(row$valid_through_day)) Inf else .p_day(row$valid_through_day))
  })
  .p_check(all(names(prereq) %in% c("DOC", "LIC", "SITE")), "ERR_UNKNOWN_PREREQUISITE")
  earliest <- .p_day(x$execution_contract$earliest_assembly_start_day)
  list(total = total, requirements = requirements, stock = stock, projects = projects,
       margin = .p_limit(sum(vapply(projects, "[[", 0, "margin"))), materials = materials,
       days = sort(days[days < horizon]), horizon = horizon, caps = capacities,
       duration = duration, prereq = prereq, known = known,
       earliest = earliest, receipts = receipts)
}

.p_receipt_stock <- function(snapshot, arrivals, day) {
  stock <- snapshot$stock
  for (r in arrivals) {
    if (r$day <= day) stock[[r$material]] <- .p_limit(sum(stock[[r$material]], r$qty))
  }
  stock
}

.p_result_shell <- function(ids, status, extra) {
  blank <- stats::setNames(vector("list", length(ids)), ids)
  list(status = status, finish_days = blank, penalty = NULL, additional_cost = .p_txt(extra),
       net_margin = NULL, ending_inventory = NULL, schedule = stats::setNames(list(), character()))
}

.p_window <- function(begin, snap, calendar, capacity) {
  duration <- snap$duration
  days <- snap$days
  occupied <- function(day) seq.int(day, length.out = duration)
  free <- function(stage, day) {
    interval <- occupied(day)
    all(interval %in% days) && all(calendar[[stage]][interval + 1L] >= capacity)
  }
  doc <- snap$prereq$DOC
  lic <- snap$prereq$LIC
  site <- snap$prereq$SITE
  if (begin < max(doc$ready, lic$ready) || begin + duration - 1 > doc$through ||
      !free("ASSEMBLY", begin)) return(NULL)
  for (test in days[days >= begin + duration]) {
    if (!free("TEST", test)) next
    installs <- days[days >= max(test + duration, site$ready) &
                       days + duration - 1 <= min(site$through, lic$through)]
    for (install in installs) {
      if (free("INSTALL", install))
        return(stats::setNames(c(begin, test, install), .p_stages))
    }
  }
  NULL
}

.p_schedule <- function(snap, arrivals, cost) {
  ids <- .p_sort(names(snap$projects))
  result <- .p_result_shell(ids, "UNDETERMINED", cost)
  at_start <- .p_receipt_stock(snap, arrivals, snap$earliest)
  start_remain <- at_start
  final_stock <- .p_receipt_stock(snap, arrivals, snap$horizon)
  result$ending_inventory <- lapply(final_stock, .p_txt)
  ready <- vapply(c("DOC", "LIC", "SITE"), function(k) !is.null(snap$prereq[[k]]$ready), TRUE)
  if (!all(ready)) return(list(result = result, at_start = at_start, remaining = start_remain))

  # For identical kit configurations the largest jointly feasible load suffices.
  # The chosen subset gets its own earliest chain for its actual load.
  calendar <- lapply(snap$caps, rep, times = snap$horizon)
  consumed <- stats::setNames(as.list(rep(0, length(snap$stock))), names(snap$stock))
  pending <- ids
  for (day in snap$days[snap$days >= snap$earliest]) {
    stock <- .p_receipt_stock(snap, arrivals, day)
    for (m in names(consumed)) stock[[m]] <- sum(stock[[m]], -consumed[[m]])
    repeat {
      if (!length(pending)) break
      first <- snap$duration
      if (day + first > snap$horizon) break
      # Search discrete, positive candidate capacity levels in descending order.
      levels <- unique(c(calendar$ASSEMBLY[day + seq_len(first)],
                         calendar$TEST, calendar$INSTALL))
      cap <- 0
      for (level in sort(levels[is.finite(levels) & levels > 0], decreasing = TRUE)) {
        if (!is.null(.p_window(day, snap, calendar, level))) { cap <- level; break }
      }
      if (cap == 0) break
      jobs <- snap$projects[pending]
      kit_key <- "#stage_capacity"
      while (kit_key %in% names(stock)) kit_key <- paste0("#", kit_key)
      limits <- stock
      limits[[kit_key]] <- cap
      for (id in pending) jobs[[id]]$requirements[[kit_key]] <- jobs[[id]]$kits
      chosen <- .p_allocate(limits, jobs)$selected
      if (!length(chosen)) break
      qty <- .p_limit(sum(vapply(jobs[chosen], "[[", 0, "kits")))
      window <- .p_window(day, snap, calendar, qty)
      for (stage in .p_stages) {
        slots <- seq.int(window[[stage]] + 1L, length.out = first)
        calendar[[stage]][slots] <- calendar[[stage]][slots] - qty
      }
      for (id in chosen) {
        result$finish_days[[id]] <- window[["INSTALL"]] + first
        result$schedule[[id]] <- as.list(window)
        for (m in names(snap$projects[[id]]$requirements)) {
          amount <- snap$projects[[id]]$requirements[[m]]
          stock[[m]] <- stock[[m]] - amount
          consumed[[m]] <- .p_limit(sum(consumed[[m]], amount))
        }
      }
      pending <- setdiff(pending, chosen)
    }
    if (day == snap$earliest) start_remain <- stock
    if (!length(pending)) break
  }
  for (m in names(consumed)) final_stock[[m]] <- .p_limit(.c_get(final_stock, m) - consumed[[m]])
  result$ending_inventory <- lapply(final_stock, .p_txt)
  # Reconstruct each resource's load from the resulting project schedule.
  for (stage in .p_stages) {
    jobs <- lapply(names(result$schedule), function(id) {
      list(id = id, start = result$schedule[[id]][[stage]], duration = snap$duration,
           load = .p_txt(snap$projects[[id]]$kits))
    })
    check <- schedule_capacity_check(.p_txt(snap$caps[[stage]]), jobs)
    if (check$status != "OK") stop("Internal error reconstructing stage capacity")
  }
  if (length(pending)) {
    result$status <- "INFEASIBLE"
  } else {
    penalty <- .p_limit(sum(vapply(snap$projects, function(p) {
      .p_limit(max(result$finish_days[[p$id]] - p$due, 0) * p$rate)
    }, 0)))
    result$status <- "OK"
    result$net_margin <- .p_txt(.p_limit(snap$margin - penalty - cost))
    result$penalty <- .p_txt(penalty)
  }
  list(result = result, at_start = at_start, remaining = start_remain)
}

plan_customer_solution <- function(inputs) {
  snap <- .p_snapshot(inputs)
  event <- inputs$disruption
  receipts <- snap$receipts
  changed <- !is.null(event) && .p_day(event$known_day) <= snap$known
  if (changed) {
    key <- .p_id(event$receipt_id)
    receipt <- receipts[[key]]
    .p_check(!is.null(receipt), "ERR_UNKNOWN_RECEIPT")
    changed <- !receipt$posted
  }
  if (changed) {
    .p_check(receipt$day == .p_day(event$original_arrival_day), "ERR_RECEIPT_CONFLICT")
    qty <- .p_dec(event$qty)
    .p_check(qty > 0 && qty <= receipt$qty, "ERR_RECEIPT_CONFLICT")
    receipts[[key]]$qty <- qty
    receipts[[key]]$day <- .p_day(event$revised_arrival_day)
    if (qty < receipt$qty) receipts <- append(receipts, list(utils::modifyList(receipt, list(qty = receipt$qty - qty))))
  }
  baseline <- .p_schedule(snap, snap$receipts, 0)$result
  disrupted <- .p_schedule(snap, receipts, 0)
  outcomes <- list(NONE = disrupted$result)
  options <- .p_named(inputs$qualified_recovery_options)
  .p_check(!"NONE" %in% names(options), "ERR_DUPLICATE_ID")
  for (id in .p_sort(names(options))) {
    action <- options[[id]]
    qty <- .p_dec(action$qty)
    .p_check(qty > 0)
    cost <- .p_dec(action$additional_cost)
    date <- .p_day(action$arrival_day)
    material <- .p_id(action$material)
    .p_check(material %in% snap$materials, "ERR_UNKNOWN_MATERIAL")
    mode <- if (is.null(action$mode)) "expedite" else action$mode
    .p_check(mode %in% c("expedite", "additional"), "ERR_RECOVERY_MODE")
    supply <- receipts
    qualified <- isTRUE(action$qualified) && !is.null(action$available_capacity) &&
      qty <= .p_dec(action$available_capacity)
    if (mode == "expedite") {
      source <- if (is.null(event$receipt_id)) NULL else supply[[event$receipt_id]]
      qualified <- qualified && changed && !is.null(source) && source$material == material &&
        source$qty >= qty && date < source$day
      if (qualified) supply[[event$receipt_id]]$qty <- source$qty - qty
    }
    if (qualified) {
      supply <- append(supply, list(list(material = material, qty = qty, day = date)))
      outcomes[[id]] <- .p_schedule(snap, supply, cost)$result
    } else {
      outcomes[[id]] <- .p_result_shell(.p_sort(names(snap$projects)), "INELIGIBLE", cost)
    }
  }
  best <- NULL
  bestmargin <- -Inf
  for (id in names(outcomes)) {
    plan <- outcomes[[id]]
    if (plan$status != "OK") next
    margin <- .p_dec(plan$net_margin, FALSE)
    if (margin > bestmargin) { best <- id; bestmargin <- margin }
  }
  result <- disrupted$result
  ids <- .p_sort(names(snap$projects))
  early <- ids[vapply(ids, function(id) {
    finish <- result$finish_days[[id]]
    !is.null(finish) && finish <= snap$projects[[id]]$due
  }, TRUE)]
  sum_early <- function(field) .p_txt(.p_limit(sum(vapply(snap$projects[early], "[[", 0, field))))
  report <- list(status = if (is.null(best)) result$status else "OK",
       total_kits = .p_txt(snap$total), requirements = lapply(snap$requirements, .p_txt),
       available_at_start = lapply(disrupted$at_start, .p_txt),
       selected_on_time_projects = as.list(early), on_time_kits = sum_early("kits"),
       unused_inventory_at_start = lapply(disrupted$remaining, .p_txt),
       on_time_project_margin = sum_early("margin"), all_base_margin = .p_txt(snap$margin),
       baseline = baseline, disrupted = result, alternatives = outcomes, best_recovery = best,
       net_recovery_improvement = if (!is.null(best) && !is.null(result$net_margin))
         .p_txt(.p_limit(bestmargin - .p_dec(result$net_margin, FALSE))) else NULL)
  if (isTRUE(inputs$impact_detail)) {
    report["first_shortage"] <- list(NULL)
    starts <- vapply(baseline$schedule,function(path) path[["ASSEMBLY"]],0)
    need <- lapply(snap$requirements,function(x) 0)
    for (tick in sort(unique(starts))) {
      ids <- .p_sort(names(starts)[starts==tick])
      for (id in ids) for (m in names(need))
        need[[m]] <- need[[m]] + snap$projects[[id]]$requirements[[m]]
      stock <- .p_receipt_stock(snap,receipts,tick)
      missing <- list()
      for (m in names(need)) if (need[[m]]>stock[[m]])
        missing[[m]] <- .p_txt(need[[m]]-stock[[m]])
      if (length(missing)) {
        report$first_shortage <- list(day=tick,shortages=missing,projects=as.list(ids))
        break
      }
    }
  }
  report
}
