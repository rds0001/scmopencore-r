.d_offer_coverage <- function(opportunities,scenarios,firm_orders,forecast_population) {
    opp <- .p_named(opportunities)
    firm <- .p_named(firm_orders)
    worlds <- .p_named(scenarios)
    empty <- stats::setNames(list(),character())
    populations <- if(is.null(forecast_population)) empty else .p_named(forecast_population)
    converted <- won <- booked <- empty
    zero <- .tariff_decimal(0)
    for(p in populations) {
        .p_id(p$material)
        .tariff_decimal(p$qty)
    }
    consume <- function(bucket,r) {
        id <- r$population_id
        if(is.null(id)) return(bucket)
        .p_check(id %in% names(populations) && identical(populations[[id]]$material,r$material),"ERR_FORECAST_POPULATION")
        prev <- bucket[[id]]
        bucket[[id]] <- .tariff_sum(if(is.null(prev)) zero else prev,.tariff_decimal(r$qty))
        bucket
    }
    for(k in names(firm)) {
        r <- firm[[k]]
        origin <- r$opportunity_id
        if(!is.null(origin)) {
            .p_check(origin %in% names(opp) && is.null(converted[[origin]]) &&
                identical(r$material,opp[[origin]]$material),"ERR_OFFER_CONVERSION")
            group <- .p_id(opp[[origin]]$group)
            .p_check(is.null(won[[group]]),"ERR_OFFER_CONVERSION")
            converted[[origin]] <- k
            won[[group]] <- origin
            if(!("population_id" %in% names(r))) r$population_id <- opp[[origin]]$population_id
            r$opportunity_id <- NULL
        }
        booked <- consume(booked,r)
        firm[[k]] <- r
    }
    for(k in names(worlds)) {
        selected <- unname(vapply(worlds[[k]]$selected,.p_id,""))
        .p_check(all(selected %in% names(opp)) && !anyDuplicated(selected),"ERR_OFFER_SELECTION")
        for(o in selected) {
            winner <- won[[opp[[o]]$group]]
            .p_check(is.null(winner) || identical(winner,o),"ERR_CONVERTED_VARIANT")
        }
        worlds[[k]]$selected <- as.list(setdiff(selected,names(converted)))
    }
    base <- demand_offer_scenarios(opp[setdiff(names(opp),names(converted))],worlds,firm)
    if(base$status!="OK") return(list(status=base$status,code=base$value$code))
    out <- base$value
    for(i in seq_along(out$scenarios)) {
        row <- out$scenarios[[i]]
        used <- booked
        selected <- worlds[[row$id]]$selected
        for(o in selected) used <- consume(used,opp[[o]])
        gross <- lapply(row$demand,.tariff_decimal)
        account <- empty
        for(k in .p_sort(names(populations))) {
            p <- populations[[k]]
            need <- .tariff_decimal(p$qty)
            used_qty <- used[[k]]
            consumed <- if(is.null(used_qty)) zero else if(.tariff_cmp(need,used_qty)<0) need else used_qty
            residual <- .tariff_difference(need,consumed)
            total <- gross[[p$material]]
            gross[[p$material]] <- .tariff_sum(if(is.null(total)) zero else total,residual)
            account[[k]] <- list(forecast=.tariff_text(need),consumed=.tariff_text(consumed),remaining=.tariff_text(residual))
        }
        row$selected_opportunity_ids <- as.list(.p_sort(unlist(selected,use.names=FALSE)))
        row$forecast_coverage <- account
        row$combined_demand <- lapply(gross,.tariff_text)
        out$scenarios[[i]] <- row
    }
    out$converted_opportunities <- converted
    out
}
