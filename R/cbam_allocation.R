.cbam_unavailable <- function(code) {
    stop(structure(list(message=code, call=NULL, code=code),
                   class=c("cbam_unavailable","error","condition")))
}

.cbam_benchmark_table <- function() {
    file <- system.file("extdata","cbam_benchmarks.json.gz",package="scmopencore",mustWork=TRUE)
    con <- gzfile(file,"rt",encoding="UTF-8")
    on.exit(close(con))
    jsonlite::fromJSON(readLines(con,warn=FALSE),simplifyVector=FALSE)$codes
}

.cbam_benchmark_sector <- function(code,table=.cbam_benchmark_table()) {
    if(!.eudr_text(code) || !grepl("^[0-9]{8}([0-9]{2})?$",code)) return(NULL)
    cn <- substr(code,1L,8L)
    if(cn=="27160000") return("electricity")
    if(!(cn %in% names(table))) return(NULL)
    if(cn=="28041000") return("hydrogen")
    sectors <- list("25"="cement","26"="iron_steel","72"="iron_steel","73"="iron_steel",
                    "76"="aluminium","28"="fertilisers","31"="fertilisers")
    sectors[[substr(cn,1L,2L)]]
}

.cbam_matches_entry <- function(entry,cn) {
    declared <- entry$commodity_code
    if(!is.null(declared) && .eudr_text(cn) && !startsWith(declared,cn) && !startsWith(cn,declared))
        return(FALSE)
    sector <- .cbam_benchmark_sector(cn)
    is.null(sector) || identical(sector,entry$sector)
}

.cbam_benchmark <- function(table, code, column, route) {
    rows <- table[[substr(code,1L,8L)]][[column]]
    if (!length(rows)) .cbam_unavailable("NO_QUALIFIED_BENCHMARK")
    tags <- names(rows)
    eligible <- !grepl("(2)",tags,fixed=TRUE)
    routes <- sub("(1)","",tags,fixed=TRUE)
    accept <- routes == ""
    if (!is.null(route))
        accept <- accept | routes %in% strsplit(route,"/",fixed=TRUE)[[1L]]
    values <- lapply(rows[eligible & accept], .q)
    if (!length(values)) .cbam_unavailable("BENCHMARK_ROUTE_UNQUALIFIED")
    candidate <- values[[which.max(vapply(values,.q_value,0))]]
    if ((column != "B" || !substr(code,1L,2L) %in% c("72","73")) &&
        any(vapply(values,function(q) .q_cmp(q,candidate)!=0,FALSE)))
        .cbam_unavailable("BENCHMARK_ROUTE_AMBIGUOUS")
    candidate
}

trade_cbam_free_allocation <- function(transaction, known_at) {
    inputs <- as.list(environment())
    compute <- function() {
        known <- .scm_day(known_at)
        if (!is.numeric(transaction$import_year) ||
            !isTRUE(transaction$import_year==2026)) .cbam_unavailable("RULE_VERSION_UNAVAILABLE")
        mass <- .q_nonnegative(transaction$quantity)
        table <- .cbam_benchmark_table()
        visit <- function(good, path) {
            id <- .p_id(good$id)
            .scm_require(!id %in% path,"ERR_PRECURSOR_CYCLE")
            code <- good$commodity_code
            .scm_require(is.character(code) && length(code)==1L && grepl("^[0-9]{8}([0-9]{2})?$",code),
                         "ERR_CLASSIFICATION")
            if (is.null(good$known_from) || .scm_day(good$known_from)>known || !isTRUE(good$verified))
                .cbam_unavailable("GOODS_EVIDENCE_UNAVAILABLE")
            if (substr(code,1L,8L)=="27160000" && !length(path)) {
                .scm_require(identical(transaction$unit,"MWH"),"ERR_QUANTITY_UNIT")
                if (known<as.Date("2025-12-25")) .cbam_unavailable("RULE_VERSION_UNAVAILABLE")
                return(list(q=.q(0),trace=list(id=id,mode="electricity",specific_allocation="0")))
            }
            if (!length(path)) .scm_require(identical(transaction$unit,"T"),"ERR_QUANTITY_UNIT")
            mode <- good$mode
            year <- if (!"reporting_year" %in% names(good)) 2026L else good$reporting_year
            if (!is.numeric(year) || !isTRUE(year==2026)) .cbam_unavailable("REPORTING_PERIOD_UNQUALIFIED")
            if (identical(mode,"verified")) {
                .scm_require(length(path)>0 && !"precursors" %in% names(good),"ERR_PRECURSOR_SCOPE")
                if (is.null(good$reporting_year) || is.null(good$specific_allocation))
                    .cbam_unavailable("PRECURSOR_SEFA_UNAVAILABLE")
                q <- .q_nonnegative(good$specific_allocation)
                return(list(q=q,trace=list(id=id,mode=mode,specific_allocation=.q_text(q))))
            }
            if (known<as.Date("2026-07-24")) .cbam_unavailable("CORRECTION_FACTOR_UNAVAILABLE")
            pieces <- list()
            upstream <- .q(0)
            if (identical(mode,"default")) {
                .scm_require(!any(c("precursors","route") %in% names(good)),"ERR_DEFAULT_BOUNDARY")
                if (is.null(good$country_table)) .cbam_unavailable("COUNTRY_TABLE_UNQUALIFIED")
                lookup <- trade_cbam_default(good$country_table,code,year,known_at)
                if (lookup$status!="OK") .cbam_unavailable(lookup$value$code)
                bm <- .cbam_benchmark(table,code,"B",lookup$value$route)
            } else {
                .scm_require(identical(mode,"actual"),"ERR_ALLOCATION_MODE")
                if (!isTRUE(good$precursors_complete) || is.null(good$precursors) ||
                    !is.list(good$precursors)) .cbam_unavailable("PRECURSOR_COVERAGE_UNQUALIFIED")
                route <- good$route
                .scm_require(is.null(route) || (is.character(route) && length(route)==1L &&
                             grepl("^[A-HJKL]$",route)),"ERR_PRODUCTION_ROUTE")
                bm <- .cbam_benchmark(table,code,"A",if(is.null(route)) NULL else paste0("(",route,")"))
                edges <- .ec_named(good$precursors)
                if (length(edges)) {
                    output <- .q_nonnegative(good$output_tonnes)
                    .scm_require(output[1L]>0)
                    for (key in names(edges)) {
                        edge <- edges[[key]]
                        consumed <- .q_nonnegative(edge$consumed_tonnes)
                        .scm_require(consumed[1L]>0)
                        ratio <- .q_div(consumed,output)
                        child <- visit(edge$good,c(path,id))
                        contribution <- .q_mul(ratio,child$q)
                        upstream <- .q_plus(upstream,contribution)
                        pieces[[length(pieces)+1L]] <- list(id=key,mass_per_tonne=.q_text(ratio),
                            contribution=.q_text(contribution),good=child$trace)
                    }
                }
            }
            process <- .q_mul(.q("0.975"),bm)
            q <- .q_plus(process,upstream)
            list(q=q,trace=list(id=id,mode=mode,benchmark=.q_text(bm),cbam_factor="0.975",cscf="1",
                 process_allocation=.q_text(process),precursor_allocation=.q_text(upstream),
                 specific_allocation=.q_text(q),precursors=pieces))
        }
        result <- visit(transaction$good,character())
        list(quantity=.q_text(mass),unit=transaction$unit,specific_allocation=.q_text(result$q),
             free_allocation=.q_text(.q_mul(mass,result$q)),trace=result$trace)
    }
    .scm_calculate("trade.cbam_free_allocation",inputs,
        tryCatch(compute(),cbam_unavailable=function(e) list(status="UNDETERMINED",code=e$code)),
        list(free_allocation="certificates",specific_allocation="tCO2e per declared unit"))
}
