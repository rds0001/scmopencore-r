.screen_condition <- function(test,facts) {
    key <- .p_id(test$fact)
    kind <- test$type
    op <- test$op
    .scm_require(kind %in% c("number","date","text","boolean"),"ERR_RULE_TYPE")
    .scm_require(op %in% c("eq","in") ||
                 (kind %in% c("number","date") && op %in% c("lt","le","ge","gt")), "ERR_RULE_OPERATOR")
    parse <- function(v) switch(kind, number=.q(v),date=.scm_day(v),text=.p_id(v),
                                boolean={.scm_require(.ec_bool(v),"ERR_RULE_TYPE");v})
    raw <- if (op=="in") test$value else list(test$value)
    .scm_require(length(raw)>0L && (op!="in" || is.list(raw) || is.atomic(raw)),"ERR_RULE_VALUE")
    choices <- lapply(raw,parse)
    if (is.null(facts[[key]])) return(NA)
    x <- parse(facts[[key]])
    cmp <- function(y) if (kind=="number") .q_cmp(x,y) else if (x==y) 0 else if (x<y) -1 else 1
    diffs <- vapply(choices,cmp,0.0)
    switch(op,eq=diffs[1]==0, "in"=any(diffs==0),lt=diffs[1]<0,le=diffs[1]<=0,
           ge=diffs[1]>=0,gt=diffs[1]>0)
}

.screen_rules <- function(transaction, profile) {
    rules <- .ec_named(profile$rules)
    .scm_require(length(rules)>0L,"ERR_EMPTY_RULE_TABLE")
    evaluated <- lapply(rules,function(r) {
        .scm_require(r$effect %in% c("PASS","BLOCK") && is.list(r$all),"ERR_RULE_EFFECT")
        tests <- vapply(r$all,.screen_condition,FALSE,facts=transaction$facts)
        false <- any(!tests,na.rm=TRUE)
        absent <- vapply(r$all[is.na(tests)],"[[","","fact")
        list(issue=.p_id(r$issue),id=r$id,priority=.ec_day(r$priority),effect=r$effect,
             state=if (false) "FALSE" else if(length(absent)) "UNKNOWN" else "TRUE", missing=absent)
    })
    ordered <- function(rows) as.list(sort(unique(as.character(rows)),method="radix"))
    issues <- list()
    triggered <- missing <- character()
    for (rows in split(evaluated,vapply(evaluated,"[[","","issue"))) {
        matched <- Filter(function(r) r$state=="TRUE",rows)
        rank <- if (length(matched)) min(vapply(matched,"[[",0L,"priority")) else NULL
        active <- Filter(function(r) r$priority==rank,matched)
        pending <- Filter(function(r) r$state=="UNKNOWN" && (is.null(rank)||r$priority<=rank),rows)
        effects <- unique(vapply(active,"[[","","effect"))
        state <- if (length(effects)>1L) "REVIEW" else if (!length(effects) ||
            any(!vapply(pending,"[[","","effect") %in% effects)) "UNDETERMINED" else effects[1]
        ids <- names(active)
        triggered <- c(triggered,ids)
        missing <- c(missing,unlist(lapply(pending,"[[","missing"),use.names=FALSE))
        issues[[rows[[1]]$issue]] <- list(status=state,priority=rank,rules=ordered(ids),pending=ordered(names(pending)))
    }
    states <- vapply(issues,"[[","","status")
    priority <- c("BLOCK","REVIEW","UNDETERMINED","PASS")
    list(status=priority[priority %in% states][1],issues=issues,triggered_rules=ordered(triggered),missing=ordered(missing))
}
