data_unit_convert <- function(qty, from_uom, to_uom, density_kg_per_l = NULL, decimal_places = NULL, conversion_context = NULL, detail=FALSE) {
    .scm_calculate("data.unit_convert", as.list(environment()), {
        mass <- c(G = 0.001, KG = 1, T = 1000)
        volume <- c(ML = 0.001, L = 1, M3 = 1000)
        factors <- c(mass, volume, EA = 1)
        .scm_require(length(from_uom) == 1 && length(to_uom) == 1 &&
                     from_uom %in% names(factors) && to_uom %in% names(factors), "ERR_UNIT")
         .scm_require(.ec_bool(detail))
        factor <- .q_div(.q(unname(factors[from_uom])), .q(unname(factors[to_uom])))
        evidence <- list()
        properties <- list()
        if (!is.null(conversion_context)) {
            ctx <- conversion_context
            id_ok <- function(x) is.character(x) && length(x)==1L && !is.na(x) && nzchar(x)
            .scm_require(is.null(density_kg_per_l) && id_ok(ctx$material) &&
                         (is.null(ctx$lot) || id_ok(ctx$lot)), "ERR_CONVERSION_CONTEXT")
            candidates <- Filter(function(r) identical(r$material,ctx$material) &&
                identical(r$lot,ctx$lot),ctx$records)
            record <- .scm_select_version(candidates,ctx$as_of,ctx$known_at)
            properties <- record$value
            .scm_require(is.list(properties) && id_ok(record$id), "ERR_CONVERSION_CONTEXT")
            evidence <- list(conversion_record_id=record$id)
            density_kg_per_l <- properties$density_kg_per_l
        }
        if (xor(from_uom=="EA",to_uom=="EA")) {
            .scm_require(!is.null(properties$kg_per_piece), "ERR_PIECE_WEIGHT_REQUIRED")
            weight <- .q_nonnegative(properties$kg_per_piece)
            .scm_require(weight[1]>0)
            factor <- if (from_uom=="EA") .q_mul(factor,weight) else .q_div(factor,weight)
        }
        if (xor(from_uom %in% names(volume), to_uom %in% names(volume))) {
            .scm_require(!is.null(density_kg_per_l), "ERR_DENSITY_REQUIRED")
            density <- .q_nonnegative(density_kg_per_l)
            .scm_require(density[1] > 0)
            factor <- if (from_uom %in% names(volume)) .q_mul(factor, density) else .q_div(factor, density)
        }
        value <- .q_mul(.q(qty),factor)
        if(detail) {
            evidence$factor <- .q_text(factor)
            evidence$factor_numerator <- sprintf("%.0f",factor[1])
            evidence$factor_denominator <- sprintf("%.0f",factor[2])
            if(is.null(decimal_places)) evidence$rounding_residual <- "0"
        }
        output <- if (is.null(decimal_places)) list(qty=.q_text(value),uom=to_uom) else {
        .scm_require(is.numeric(decimal_places) && length(decimal_places)==1L && is.finite(decimal_places) &&
                     decimal_places==floor(decimal_places) && decimal_places>=0 && decimal_places<=12,"ERR_PRECISION")
        scale <- 10^decimal_places
        scaled <- .q_mul(value,.q(scale))
        n <- abs(scaled[1])
        d <- scaled[2]
        digits <- floor(n/d)
        rem <- n-digits*d
        rounded <- .q_reduce(sign(scaled[1])*(digits+as.numeric(rem>=d-rem)),scale)
        list(qty=.q_text(rounded),uom=to_uom,rounding="ROUND_HALF_UP",
             rounding_residual=.q_text(.q_plus(value,rounded,-1)),decimal_places=decimal_places)
        }
        c(output,evidence)
    })
}

.scm_day <- function(x) {
    .scm_require(is.character(x) && length(x) == 1L && !is.na(x) &&
                 grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x))
    parsed <- as.Date(x, format = "%Y-%m-%d")
    .scm_require(!is.na(parsed) && format(parsed, "%Y-%m-%d") == x)
    parsed
}

data_asof <- function(records, as_of, known_at, key_fields=NULL) {
    .scm_calculate("data.asof", as.list(environment()), {
        if(is.null(key_fields)) {
            record <- .scm_select_version(.scm_publication_intervals(records,character()),as_of,known_at)
            list(record_id=record$id,value=record$value)
        } else .scm_group_versions(records,key_fields,.scm_day(as_of),.scm_day(known_at))
    })
}

.scm_publication_intervals <- function(records,fields) {
    pub <- vapply(records,function(r) "available_at" %in% names(r),FALSE)
    if(!any(pub)) return(records)
    key <- vapply(records,function(r) as.character(jsonlite::toJSON(
        unname(lapply(c(fields,"valid_from","valid_to"),function(k) r[[k]])),auto_unbox=TRUE,null="null")),"")
    for(ids in split(seq_along(records),key)) {
        if(!any(pub[ids])) next
        .scm_require(all(pub[ids]),"ERR_REVISION_FORMAT")
        dates <- vapply(records[ids],function(r) {
            .scm_require(!any(c("known_from","known_to") %in% names(r)),"ERR_REVISION_FORMAT")
            .scm_day(r$available_at)
            r$available_at
        },"")
        ordered <- sort(unique(dates),method="radix")
        for(i in ids) {
            day <- records[[i]]$available_at
            j <- match(day,ordered)
            records[[i]]$known_from <- day
            records[[i]]["known_to"] <- list(if(j<length(ordered)) ordered[j+1L])
        }
    }
    records
}

.scm_interval_reasons <- function(r,effective,known) {
    .scm_require(all(c("id","value","valid_from","valid_to","known_from","known_to") %in% names(r)))
    reasons <- character()
    for(prefix in c("valid","known")) {
        t <- if(prefix=="valid") effective else known
        start <- .scm_day(r[[paste0(prefix,"_from")]])
        end <- r[[paste0(prefix,"_to")]]
        if(!is.null(end)) {
            end <- .scm_day(end)
            .scm_require(end>start,"ERR_INTERVAL")
        }
        if(t<start) reasons <- c(reasons,paste0(toupper(prefix),"_NOT_STARTED"))
        else if(!is.null(end) && t>=end) reasons <- c(reasons,paste0(toupper(prefix),"_ENDED"))
    }
    reasons
}

.scm_group_versions <- function(records,fields,effective,known) {
    fields <- unname(unlist(fields,use.names=FALSE))
    .scm_require(is.character(fields) && length(fields)>0 && all(nzchar(fields)) && !anyDuplicated(fields),"ERR_BUSINESS_KEY")
    if(!length(records)) return(list(status="OK",groups=list()))
    records <- .scm_publication_intervals(records,fields)
    keys <- lapply(records,function(r) {
        key <- lapply(fields,function(f) r[[f]])
        .scm_require(all(vapply(key,.eudr_text,FALSE)),"ERR_BUSINESS_KEY")
        stats::setNames(key,fields)
    })
    columns <- lapply(fields,function(f) vapply(keys,"[[","",f))
    ids <- vapply(records,function(r) {.scm_require(.eudr_text(r$id),"ERR_DUPLICATE_VERSION"); r$id},"")
    sorted <- do.call(order,c(unname(columns),list(ids,method="radix")))
    groups <- list()
    current <- NULL
    for(i in sorted) {
        if(!identical(keys[[i]],current)) {
            current <- keys[[i]]
            groups[[length(groups)+1L]] <- list(key=current,matching_ids=list(),excluded=list())
        }
        j <- length(groups)
        g <- groups[[j]]
        r <- records[[i]]
        .scm_require(!identical(g$last_id,r$id),"ERR_DUPLICATE_VERSION")
        g$last_id <- r$id
        reasons <- .scm_interval_reasons(r,effective,known)
        if(length(reasons)) g$excluded <- c(g$excluded,list(list(record_id=r$id,reasons=as.list(reasons))))
        else {
            g$matching_ids <- c(g$matching_ids,list(r$id))
            g$record_id <- r$id
            g["value"] <- list(r$value)
        }
        groups[[j]] <- g
    }
    groups <- lapply(groups,function(g) {
        n <- length(g$matching_ids)
        g$status <- if(n==1L) "SELECTED" else if(n) "CONFLICT" else "GAP"
        g$last_id <- NULL
        if(n!=1L) {g$record_id <- NULL; g$value <- NULL}
        g
    })
    list(status=if(all(vapply(groups,function(g) g$status=="SELECTED",FALSE))) "OK" else "UNDETERMINED",groups=groups)
}

.scm_select_version <- function(records,as_of,known_at) {
    effective <- .scm_day(as_of)
    known <- .scm_day(known_at)
    matches <- Filter(function(r) !length(.scm_interval_reasons(r,effective,known)),records)
    .scm_require(length(matches)>0,"ERR_NO_VERSION")
    .scm_require(length(matches)==1,"ERR_AMBIGUOUS_VERSION")
    matches[[1L]]
}

demand_consume_forecast <- function(forecasts, orders, period_order = NULL, backward = 0L,
                                    forward = 0L, direction = "backward_first",
                                    population_fields = NULL, trace = FALSE) {
    inputs <- as.list(environment())
    .p_seed("demand.consume_forecast", inputs, function() {
        .p_check(is.logical(trace) && length(trace) == 1L && !is.na(trace))
        if (is.null(population_fields)) {
            .p_check(!length(forecasts) || !is.null(names(forecasts)), "ERR_FORECAST_POPULATION")
            return(.consume_periods(forecasts, orders, period_order, backward, forward, direction, trace))
        }
        fields <- unname(vapply(population_fields, .p_id, ""))
        .p_check(length(fields) > 0L && !anyDuplicated(fields) &&
                 !any(fields %in% c("id", "qty", "period", "cancelled")), "ERR_FORECAST_POPULATION")
        .p_check(is.list(forecasts) && is.null(names(forecasts)), "ERR_FORECAST_POPULATION")
        rows <- unname(.p_named(orders))
        all_rows <- c(forecasts, rows)
        key <- function(row) {
            .p_check(is.list(row) && all(fields %in% names(row)), "ERR_FORECAST_POPULATION")
            unname(vapply(row[fields], .p_id, ""))
        }
        keys <- lapply(all_rows, key)
        ids <- vapply(keys, function(x) as.character(jsonlite::toJSON(x)), "")
        periods <- period_order
        if (is.null(periods)) {
            .p_check(.p_day(backward) == 0L && .p_day(forward) == 0L)
            periods <- .p_sort(unique(vapply(all_rows, function(r) .p_id(r$period), "")))
        }
        empty <- .consume_periods(list(), list(), periods, backward, forward, direction, TRUE)
        totals <- lapply(empty$periods, function(row) lapply(row, .p_dec))
        first <- which(!duplicated(ids))
        if (length(first)) {
            columns <- lapply(seq_along(fields), function(i) vapply(keys[first], "[[", "", i))
            first <- first[do.call(order, c(columns, list(method="radix")))]
        }
        groups <- split(seq_along(ids), ids)
        populations <- lapply(first, function(i) {
            ix <- groups[[ids[i]]]
            buckets <- list()
            for (j in ix[ix <= length(forecasts)]) {
                row <- forecasts[[j]]
                period <- .p_id(row$period)
                buckets[[period]] <- .p_limit(.c_get(buckets, period) + .p_dec(row$qty))
            }
            firm <- ix[ix > length(forecasts)] - length(forecasts)
            details <- .consume_periods(lapply(buckets, .p_txt), rows[firm], periods,
                                        backward, forward, direction, TRUE)
            for (period in names(totals)) {
                totals[[period]] <<- Map(function(a,b) .p_limit(a + .p_dec(b)),
                                         totals[[period]], details$periods[[period]])
            }
            c(list(population=stats::setNames(as.list(keys[[i]]), fields)), details)
        })
        total <- sum(vapply(totals, "[[", 0, "total"))
        list(periods=lapply(totals, function(row) lapply(row,.p_txt)),
             total_requirement=.p_txt(total), populations=populations)
    })
}

.consume_periods <- function(forecasts, orders, period_order, backward, forward, direction, trace) {
        base <- .p_map(forecasts,.p_dec)
        rows <- .p_named(orders)
        before <- .p_day(backward)
        after <- .p_day(forward)
        .p_check(direction %in% c("backward_first","forward_first"))
        used <- unique(c(names(base),vapply(rows,function(r) .p_id(r$period),"")))
        extended <- trace || !is.null(period_order) || before>0L || after>0L
        if (is.null(period_order)) {
            .p_check(!before && !after)
            periods <- .p_sort(used)
        } else periods <- vapply(period_order,.p_id,"")
        .p_check(!anyDuplicated(periods) && all(used %in% periods))
        remaining <- stats::setNames(vapply(periods,function(k) .c_get(base,k),0),periods)
        booked <- stats::setNames(rep(0,length(periods)),periods)
        links <- list()
        due <- match(vapply(rows,"[[","","period"),periods)
        for (i in order(due,names(rows),method="radix")) {
            r <- rows[[i]]
            .p_check(!"cancelled" %in% names(r) || (is.logical(r$cancelled)&&length(r$cancelled)==1L&&!is.na(r$cancelled)))
            q <- .p_dec(r$qty)
            if (isTRUE(r$cancelled)) next
            t <- due[i]
            booked[t] <- .p_limit(booked[t]+q)
            prev <- if(before && t>1L) seq.int(t-1L,max(1,t-as.double(before))) else integer()
            nextp <- if(after && t<length(periods)) seq.int(t+1L,min(length(periods),t+as.double(after))) else integer()
            candidates <- c(t,if(direction=="backward_first") c(prev,nextp) else c(nextp,prev))
            for (d in candidates) {
                take <- min(q,remaining[d])
                if (take>0) {
                    remaining[d] <- remaining[d]-take
                    q <- q-take
                    if (extended) links[[length(links)+1L]] <- list(order_id=r$id,forecast_period=periods[d],qty=.p_txt(take))
                }
                if (!q) break
            }
        }
        ledger <- lapply(seq_along(periods),function(i) list(firm=.p_txt(booked[i]),remaining_forecast=.p_txt(remaining[i]),
                                                             total=.p_txt(booked[i]+remaining[i])))
        out <- list(periods=stats::setNames(ledger,periods),total_requirement=.p_txt(.p_limit(sum(booked,remaining))))
        if (extended) out$consumption <- links
        out
}

data_validate <- function(tables,contracts,detail=FALSE) {
    .scm_calculate("data.validate",as.list(environment()),{
        .scm_require(.ec_bool(detail))
        .scm_require(setequal(names(tables),names(contracts)),"ERR_TABLE_SCHEMA")
        findings <- list()
        for (tab in names(tables)) {
            spec <- contracts[[tab]]
            keys <- unlist(spec$key,use.names=FALSE)
            .scm_require(length(keys)>0 && all(keys %in% names(spec$fields)))
            encode <- function(row,fields) as.character(jsonlite::toJSON(
                unname(lapply(fields,function(f) row[[f]])),auto_unbox=TRUE,null="null",digits=NA))
            for(rule in spec$fields) {
                for(pair in list(c("unit_field","allowed_units"),c("missing_reason_field","allowed_missing_reasons"))) {
                    if(any(pair %in% names(rule))) {
                        field <- rule[[pair[1L]]]
                        choices <- rule[[pair[2L]]]
                        .scm_require(.eudr_text(field) && field %in% names(spec$fields) && length(choices)>0 &&
                            all(vapply(choices,.eudr_text,FALSE)),"ERR_FIELD_SCHEMA")
                    }
                }
            }
            for(b in spec$intervals) {
                f <- c(b$start_field,b$end_field)
                .scm_require(length(f)==2L && all(f %in% names(spec$fields)) && !anyDuplicated(f) &&
                    all(vapply(spec$fields[f],function(x) identical(x$type,"date"),FALSE)),"ERR_INTERVAL_SCHEMA")
            }
            refs <- lapply(spec$references,function(ref) {
                f <- unlist(if (is.null(ref[["fields"]])) ref[["field"]] else ref[["fields"]],use.names=FALSE)
                target <- unlist(if (is.null(ref[["target_fields"]])) ref[["target_field"]] else ref[["target_fields"]],use.names=FALSE)
                tab_name <- ref[["target_table"]]
                .scm_require(length(f)>0 && length(f)==length(target) && !anyDuplicated(f) && !anyDuplicated(target) &&
                    all(f %in% names(spec$fields)) && length(tab_name)==1L && tab_name %in% names(contracts) &&
                    all(target %in% names(contracts[[tab_name]]$fields)),"ERR_REFERENCE_SCHEMA")
                index <- new.env(parent=emptyenv(),hash=TRUE)
                cardinality <- if(is.null(ref$cardinality)) "exists" else ref$cardinality
                .scm_require(cardinality %in% c("exists","many_to_one"),"ERR_REFERENCE_SCHEMA")
                for (other in tables[[tab_name]]) {
                    id <- encode(other,target)
                    count <- get0(id,index,inherits=FALSE,ifnotfound=0)
                    assign(id,count+1,envir=index)
                }
                list(fields=f,index=index,cardinality=cardinality)
            })
            seen <- new.env(parent=emptyenv(),hash=TRUE)
            for (row in tables[[tab]]) {
                key <- as.character(jsonlite::toJSON(unname(row[keys]),auto_unbox=TRUE,null="null"))
                add <- function(field,code) {
                    findings[[length(findings)+1L]] <<- list(table=tab,row_key=key,field=field,code=code)
                }
                if (exists(key,seen,inherits=FALSE)) add(paste(keys,collapse=","),"DUPLICATE_KEY")
                assign(key,TRUE,envir=seen)
                for (field in names(spec$fields)) {
                    rule <- spec$fields[[field]]
                    val <- row[[field]]
                    if (is.null(val)) {
                        if (field %in% keys || !isTRUE(rule$nullable)) add(field,"MISSING")
                        else if(!is.null(rule$missing_reason_field) &&
                                !any(vapply(rule$allowed_missing_reasons,identical,FALSE,row[[rule$missing_reason_field]])))
                            add(field,"MISSING_REASON")
                        next
                    }
                    if(!is.null(rule$unit_field) && !any(vapply(rule$allowed_units,identical,FALSE,row[[rule$unit_field]])))
                        add(field,"INVALID_UNIT")
                    ok <- tryCatch(switch(rule$type,
                        decimal={
                            if(is.character(val)) {
                                .scm_require(length(val)==1L && !is.na(val))
                                mag <- .tariff_decimal(sub("^[+-]","",val))
                                .scm_require(grepl("^[+-]?[0-9]+([.][0-9]+)?$",val))
                                (!isTRUE(rule$nonnegative) || !startsWith(val,"-") || !any(mag$d)) &&
                                    (!isTRUE(rule$integral) || mag$s==0L)
                            } else {
                                n <- .scm_num(val)
                                (!isTRUE(rule$nonnegative)||n>=0) && (!isTRUE(rule$integral)||n==trunc(n))
                            }
                        },
                        date={.scm_day(val);TRUE},
                        integer=is.numeric(val) && length(val)==1 && is.finite(val) && val==trunc(val) &&
                                (!isTRUE(rule$nonnegative)||val>=0),
                        boolean=.ec_bool(val),string=is.character(val)&&length(val)==1,
                        FALSE),scm_input_error=function(e) FALSE)
                    if (!isTRUE(ok)) add(field,"INVALID_VALUE")
                }
                for(b in spec$intervals) {
                    start <- row[[b$start_field]]
                    end <- row[[b$end_field]]
                    if(is.null(start) || is.null(end)) next
                    valid <- tryCatch(.scm_day(start)<.scm_day(end),scm_input_error=function(e) NA)
                    if(identical(valid,FALSE)) add(b$end_field,"INVALID_INTERVAL")
                }
                for (ref in refs) {
                    missing <- vapply(ref$fields,function(f) is.null(row[[f]]),TRUE)
                    if (all(missing)) next
                    label <- paste(ref$fields,collapse=",")
                    if (any(missing)) add(label,"INCOMPLETE_REFERENCE")
                    else {
                        count <- get0(encode(row,ref$fields),ref$index,inherits=FALSE,ifnotfound=0)
                        if(count==0) add(label,"UNKNOWN_REFERENCE")
                        else if(ref$cardinality=="many_to_one" && count!=1) add(label,"AMBIGUOUS_REFERENCE")
                    }
                }
            }
        }
        if (length(findings)) {
            vec <- function(k) vapply(findings,"[[","",k)
            findings <- findings[order(vec("table"),vec("row_key"),vec("field"),vec("code"),method="radix")]
        }
        out <- list(status=if(length(findings)) "VIOLATION" else "OK",findings=findings)
        if(detail) out["validated_tables"] <- list(if(!length(findings)) tables)
        out
    })
}

data_replay_inventory <- function(opening,events,cutoff,known_at,snapshot=NULL,detail=FALSE) {
    inputs <- as.list(environment())
    compute <- function() {
        cutoff <- .ec_day(cutoff)
        knowledge <- .ec_day(known_at)
        .scm_require(.ec_bool(detail))
        if(!is.null(snapshot)) {
            start <- .ec_day(snapshot$through_day)
            known <- .ec_day(snapshot$known_at)
            .scm_require(start<=cutoff && known<=knowledge,"ERR_SNAPSHOT_CUTOFF")
            visible <- .ec_named(Filter(function(r) .ec_day(r$known_day)<=knowledge && .ec_day(r$day)<=cutoff,events))
            prior <- vapply(visible,function(r) r$day<=start,FALSE)
            if(any(vapply(visible[prior],function(r) r$known_day>known,FALSE)) ||
               any(vapply(visible[!prior],function(r) !is.null(r$reverses) && r$reverses %in% names(visible)[prior],FALSE)))
                return(list(status="UNDETERMINED",code="SNAPSHOT_REBASE_REQUIRED"))
            events <- unname(visible[!prior])
        }
        if(any(vapply(opening,function(b) is.list(b) && "pools" %in% names(b),FALSE)))
            return(.custody_replay(opening,events,cutoff,knowledge,detail))
        stock <- blocked <- held <- transit <- trace <- list()
        id_value <- function(x) {
            .scm_require(is.character(x) && length(x)==1L && nzchar(trimws(x)))
            x
        }
        for (loc in names(opening)) {
            id_value(loc)
            b <- opening[[loc]]
            if (!is.list(b)) b <- list(on_hand=b)
            stock[[loc]] <- .q_nonnegative(b$on_hand)
            blocked[[loc]] <- if(is.null(b$blocked)) .q(0) else .q_nonnegative(b$blocked)
            for(id in names(b$incoming_transit)) {
                id_value(id)
                qty <- .q_nonnegative(b$incoming_transit[[id]])
                .scm_require(qty[1]>0 && is.null(transit[[id]]),"ERR_TRANSFER_ID")
                transit[[id]] <- list(destination=loc,qty=qty)
            }
            for(k in names(b$commitments))
                held[[loc]][[id_value(k)]] <- .q_nonnegative(b$commitments[[k]])
        }
        available <- function(loc) {
            reserved <- Reduce(.q_plus,held[[loc]],init=.q(0))
            .q_plus(.q_plus(stock[[loc]],blocked[[loc]],-1),reserved,-1)
        }
        .scm_require(all(vapply(names(stock),function(k) available(k)[1]>=0,FALSE)),"ERR_STOCK_BALANCE")
        rows <- Filter(function(r) .ec_day(r$known_day)<=knowledge && .ec_day(r$day)<=cutoff,events)
        rows <- .ec_named(rows)
        ix <- order(vapply(rows,function(r) .ec_day(r$day),0L),
                    vapply(rows,function(r) .ec_day(r$sequence),0L),names(rows),method="radix")
        posted <- list()
        reversed <- character()
        transfer_ids <- names(transit)
        for (event in rows[ix]) {
            reverse <- identical(event$kind,"reverse")
            if (reverse) {
                target <- event$reverses
                .scm_require(length(target)==1L && target %in% names(posted) && !(target %in% reversed),
                             "ERR_REVERSAL_REFERENCE")
                r <- posted[[target]]
                .scm_require((is.null(event$location) || identical(event$location,r$location)) &&
                             (is.null(event$qty) || .q_cmp(.q_nonnegative(event$qty),.q_nonnegative(r$qty))==0),
                             "ERR_REVERSAL_CONFLICT")
                reversed <- c(reversed,target)
            } else {
                r <- event
                posted[[r$id]] <- r
            }
            loc <- r$location
            kind <- r$kind
            qty <- .q_nonnegative(r$qty)
            delta <- if(reverse) .q_mul(qty,.q(-1)) else qty
            .scm_require(length(loc)==1L && loc %in% names(stock))
            if (kind %in% c("reserve","release") || (kind=="issue" && !is.null(r$commitment_id))) {
                id <- id_value(r$commitment_id)
                old <- held[[loc]][[id]]
                if (is.null(old)) old <- .q(0)
                held[[loc]][[id]] <- .q_plus(old,delta,if(kind=="reserve") 1 else -1)
                .scm_require(held[[loc]][[id]][1]>=0,"ERR_COMMITMENT_BALANCE")
            }
            if (kind %in% c("issue","receipt")) {
                stock[[loc]] <- .q_plus(stock[[loc]],delta,if(kind=="receipt") 1 else -1)
            } else if (kind %in% c("hold","unhold")) {
                blocked[[loc]] <- .q_plus(blocked[[loc]],delta,if(kind=="hold") 1 else -1)
            } else if (kind == "dispatch") {
                id <- id_value(r$transfer_id)
                .scm_require(r$destination %in% names(stock) && r$destination != loc)
                if(reverse) {
                    tr <- transit[[id]]
                    .scm_require(!is.null(tr) && tr$destination==r$destination && .q_cmp(tr$qty,qty)==0,
                                 "ERR_TRANSIT_BALANCE")
                    transit[[id]] <- NULL
                } else {
                    .scm_require(!(id %in% transfer_ids),"ERR_TRANSFER_ID")
                    transfer_ids <- c(transfer_ids,id)
                    transit[[id]] <- list(destination=r$destination,qty=qty)
                }
                stock[[loc]] <- .q_plus(stock[[loc]],delta,-1)
            } else if (kind == "receive_transfer") {
                id <- id_value(r$transfer_id)
                tr <- transit[[id]]
                .scm_require(!is.null(tr) && tr$destination==loc && .q_cmp(tr$qty,delta)>=0,"ERR_TRANSIT_BALANCE")
                transit[[id]]$qty <- .q_plus(tr$qty,delta,-1)
                stock[[loc]] <- .q_plus(stock[[loc]],delta)
            } else .scm_require(kind %in% c("reserve","release"),"ERR_MOVEMENT_KIND")
            free <- available(loc)
            .scm_require(blocked[[loc]][1]>=0 && free[1]>=0,"ERR_STOCK_BALANCE")
            row <- list(event=event$id,location=loc,on_hand=.q_text(stock[[loc]]),free=.q_text(free))
            if(detail) {
                row$day <- event$day
                row$blocked <- .q_text(blocked[[loc]])
                row$reserved <- .q_text(Reduce(.q_plus,held[[loc]],init=.q(0)))
            }
            trace <- c(trace,list(row))
        }
        tr <- lapply(Filter(function(v) v$qty[1]!=0,transit),function(v) .q_text(v$qty))
        if (!length(tr)) tr <- stats::setNames(list(),character())
        out <- list(on_hand=lapply(stock,.q_text),free=stats::setNames(lapply(names(stock),function(k) .q_text(available(k))),names(stock)),
             in_transit=tr,trace=trace)
        if(detail) {
            out$blocked <- lapply(blocked,.q_text)
            out$reserved <- stats::setNames(lapply(names(stock),function(k) .q_text(Reduce(.q_plus,held[[k]],init=.q(0)))),names(stock))
        }
        out
    }
    .scm_calculate("data.replay_inventory",inputs,compute(),limits="Single stock ledger and unit; transfer pairs use a transit ID.")
}
