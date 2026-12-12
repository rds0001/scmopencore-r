# Engineering approval of complete revision-specific bills.
.cf_ids <- function(x) {
    values <- unname(vapply(x,.p_id,""));.p_check(!anyDuplicated(values));values
}
.cf_amounts <- function(x,allow_zero=FALSE) {
    .p_map(x,function(q) {a <- .q_nonnegative(q);.p_check(allow_zero||a[1]>0);a})
}
.cf_within <- function(row,prefix,at) {
    start <- .p_day(.mb_value(row[[paste0(prefix,"_from")]],0));end <- row[[paste0(prefix,"_to")]]
    .p_check(is.null(end)||.p_day(end)>start,"ERR_INTERVAL")
    start<=at && (is.null(end)||at<end)
}
.cf_gate <- function(value,at,known) {
    if(is.list(value)&&!is.null(value)) {
        matches <- Filter(function(r) .cf_within(r,"known",known)&&.cf_within(r,"valid",at),value)
        value <- if(length(matches)==1L) matches[[1L]]$value else NULL
    }
    .p_check(is.null(value)||.ec_bool(value),"ERR_CONFIGURATION_EVIDENCE");value
}
.cf_shortages <- function(required,stock) {
    out <- .mb_empty()
    for(k in .p_sort(names(required))) {
        diff <- .q_plus(required[[k]],.mb_value(stock[[k]],.q(0)),-1)
        if(diff[1]>0) out[[k]] <- .q_text(diff)
    }
    out
}
.cf_bill <- function(row) {
    actual <- .cf_amounts(row$components);shortage <- .cf_shortages(.cf_amounts(row$required_components),actual)
    pairs <- list()
    for(items in row$incompatible_pairs) {
        pair <- .cf_ids(items);.p_check(length(pair)==2L)
        if(all(pair %in% names(actual))) pairs[[length(pairs)+1L]] <- as.list(.p_sort(pair))
    }
    if(length(pairs)) pairs <- pairs[order(vapply(pairs,function(p) paste(unlist(p),collapse='\r'),''),method='radix')]
    list(missing_components=shortage,incompatible_pairs=pairs)
}
.cf_evaluate <- function(candidates,facts,as_of,m) {
    at <- .p_day(as_of);known <- .p_day(.mb_value(m$known_at,at));.p_check(is.list(facts))
    parts <- .p_named(m$parts);slots <- .p_named(m$base_configuration);.p_check(length(parts)>0 && length(slots)>0)
    visible <- names(Filter(function(p) .cf_within(p,"known",known),parts))
    for(k in setdiff(names(parts),visible)) parts[[k]] <- list(id=k,functions=list(),material=NULL,revision=NULL)
    revision <- vapply(parts[visible],function(p) {
        .cf_ids(p$functions);as.character(jsonlite::toJSON(c(.p_id(p$material),.p_id(p$revision))))
    },"");.p_check(!anyDuplicated(revision),"ERR_PART_REVISION")
    for(s in slots) .p_check(s$part %in% names(parts)&&.q_nonnegative(s$qty)[1]>0)
    rules <- .p_named(Filter(function(r) .cf_within(r,"known",known),.mb_value(m$substitutions,list())))
    for(r in rules) {
        .p_check(all(c(r$from_part,r$to_part) %in% names(parts)) && !identical(r$from_part,r$to_part),"ERR_SUBSTITUTION_PART")
        .p_check(all(names(.cf_amounts(r$extras)) %in% names(parts)),"ERR_SUBSTITUTION_PART")
    }
    joint <- .p_named(Filter(function(r) .cf_within(r,"known",known)&&.cf_within(r,"valid",at),.mb_value(m$compatibility_rules,list())))
    for(r in joint) .p_check(length(r$parts)>0 && all(.cf_ids(r$parts) %in% names(parts)),"ERR_COMPATIBILITY_PART")
    stock <- if(!is.null(m$available)) .cf_amounts(m$available,TRUE)
    .p_check(all(names(stock) %in% names(parts)),"ERR_INVENTORY_PART")
    functions <- .cf_ids(m$required_functions);app <- .mb_value(m$application,list());.p_check(is.list(app))
    limit <- .p_day(.mb_value(m$max_configurations,10000));.p_check(limit>0)
    exceeds <- function(n) list(status="NOT_SOLVED",code="ERR_CONFIGURATION_LIMIT",candidate_count=if(n<2^53) sprintf("%.0f",n),limit=limit)
    if(is.null(candidates)) {
        options <- lapply(slots[.p_sort(names(slots))],function(s) c("",.p_sort(names(Filter(function(r) identical(s$part,r$from_part),rules)))))
        count <- prod(lengths(options));if(count>limit) return(exceeds(count))
        candidates <- vector('list',count)
        for(i in seq_len(count)) {
            remaining <- i-1;choices <- .mb_empty()
            for(s in rev(names(options))) {
                opts <- options[[s]];pos <- remaining %% length(opts)+1L;remaining <- remaining %/% length(opts)
                if(nzchar(opts[pos])) choices[[s]] <- unname(opts[pos])
            }
            candidates[[i]] <- list(id=sprintf("CFG-%08d",i),choices=choices)
        }
    }
    if(length(candidates)>limit) return(exceeds(length(candidates)))
    rows <- .p_named(candidates);records <- costs <- .mb_empty();eligible <- blocked <- undetermined <- character()
    for(key in .p_sort(names(rows))) {
        cnd <- rows[[key]];choices <- cnd$choices;.p_check(is.list(choices)&&all(names(choices) %in% names(slots)),"ERR_CONFIGURATION_SLOT")
        missing <- failed <- provided <- character();inventory <- extras <- lines <- .mb_empty();adj <- .q(0)
        gate <- function(k,x) {if(is.null(x)) missing <<- c(missing,k) else if(!x) failed <<- c(failed,k)}
        evidence <- function(r) for(k in .cf_ids(r$requires)) gate(k,.cf_gate(facts[[k]],at,known))
        use <- function(k,q) {
            inventory[[k]] <<- .q_plus(.mb_value(inventory[[k]],.q(0)),q);p <- parts[[k]]
            if(!k %in% visible) {missing <<- c(missing,paste0("revision:",k));return()}
            provided <<- union(provided,.cf_ids(p$functions));evidence(p)
            if(!.cf_within(p,"valid",at)) failed <<- c(failed,paste0("revision:",k))
        }
        evidence(cnd)
        for(s in .p_sort(names(slots))) {
            slot <- slots[[s]];original <- part <- slot$part;qty <- amount <- .q_nonnegative(slot$qty);selected <- choices[[s]]
            needed <- .cf_ids(.mb_value(slot$required_functions,parts[[original]]$functions))
            if(is.null(slot$required_functions) && !original %in% visible) missing <- c(missing,paste0("revision:",original))
            assembly <- character()
            if(!is.null(selected)) {
                r <- rules[[.p_id(selected)]]
                if(is.null(r)||!identical(r$from_part,original)) {
                    failed <- c(failed,paste0("direction:",s));lines[[s]] <- list(base_part=original,rule=selected,part=NULL,qty="0");next
                }
                if(!.cf_within(r,"valid",at)) failed <- c(failed,paste0("expiry:",selected))
                .p_check(is.null(r$qualified)||.ec_bool(r$qualified));gate(paste0("approval:",selected),r$qualified);evidence(r)
                assembly <- .cf_ids(r$provides_functions)
                for(k in names(r$application)) gate(paste0("application:",selected,":",k),if(is.null(app[[k]])) NULL else identical(app[[k]],r$application[[k]]))
                part <- r$to_part;ratio <- .q_nonnegative(.mb_value(r$ratio,1));.p_check(ratio[1]>0);amount <- .q_mul(qty,ratio)
                adj <- .q_plus(adj,.q_mul(qty,.q_nonnegative(.mb_value(r$additional_cost,0))))
                rates <- .cf_amounts(r$extras)
                for(k in names(rates)) {q <- .q_mul(qty,rates[[k]]);extras[[k]] <- .q_plus(.mb_value(extras[[k]],.q(0)),q);use(k,q)}
            }
            use(part,amount);p <- parts[[part]];supports <- union(assembly,.cf_ids(p$functions));provided <- union(provided,supports)
            for(f in setdiff(needed,supports)) {msg <- paste0("function:",s,":",f);if(part %in% visible) failed <- c(failed,msg) else missing <- c(missing,msg)}
            lines[[s]] <- list(base_part=original,part=part,material=p$material,revision=p$revision,qty=.q_text(amount),rule=selected,rule_version=if(!is.null(selected)) .mb_value(r$version,selected))
        }
        if("installed_bill" %in% names(cnd)) {
            actual <- .cf_amounts(cnd$installed_bill)
            .p_check(all(names(actual) %in% names(parts)),"ERR_SUBSTITUTION_PART")
            for(k in union(names(actual),names(inventory))) {
                delta <- .q_plus(.mb_value(actual[[k]],.q(0)),.mb_value(inventory[[k]],.q(0)),-1)
                if(delta[1]<0) failed <- c(failed,paste0("quantity:",k))
                if(delta[1]>0) use(k,delta)
            }
        }
        hidden <- length(setdiff(names(inventory),visible))>0
        for(f in setdiff(functions,provided)) {msg <- paste0("function:",f);if(hidden) missing <- c(missing,msg) else failed <- c(failed,msg)}
        for(k in names(joint)) {
            r <- joint[[k]];if(all(.cf_ids(r$parts) %in% names(inventory))) {
                flag <- .mb_value(r$incompatible,FALSE);.p_check(.ec_bool(flag))
                if(flag) failed <- c(failed,paste0("incompatible:",k));evidence(r)
            }
        }
        shortage <- if(!is.null(stock)) .cf_shortages(inventory,stock) else .mb_empty()
        for(k in names(shortage)) failed <- c(failed,paste0("stock:",k))
        cost <- adj;for(k in names(inventory)) cost <- .q_plus(cost,.q_mul(inventory[[k]],.q_nonnegative(.mb_value(parts[[k]]$unit_cost,0))))
        state <- if(length(failed)) "BLOCK" else if(length(missing)) "REVIEW" else "ELIGIBLE"
        if(state=="BLOCK") blocked <- c(blocked,key) else if(state=="REVIEW") undetermined <- c(undetermined,key) else eligible <- c(eligible,key)
        costs[[key]] <- cost;records[[key]] <- list(status=state,failed=as.list(.p_sort(unique(failed))),missing=as.list(.p_sort(unique(missing))),
           components=lapply(inventory,.q_text),extras=lapply(extras,.q_text),missing_components=shortage,slots=lines,cost=if(!hidden) .q_text(cost))
    }
    best <- NULL
    for(k in eligible) if(is.null(best)||.q_cmp(costs[[k]],costs[[best]])<0) best <- k
    before <- function(k) {if(is.null(best)||is.null(records[[k]]$cost)) return(TRUE);diff <- .q_cmp(costs[[k]],costs[[best]]);diff<0 || (diff==0&&.p_sort(c(k,best))[1L]==k)}
    doubtful <- any(vapply(undetermined,before,FALSE))
    list(status=if(doubtful) "UNDETERMINED" else if(!is.null(best)) "OK" else "INFEASIBLE",best=best,eligible=as.list(eligible),blocked=as.list(blocked),undetermined=as.list(undetermined),configurations=records)
}
