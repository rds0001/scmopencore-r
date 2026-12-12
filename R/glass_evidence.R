.ppwr_glass <- function(e,at,visible) {
    keys <- c("glass_packaging","no_intentional_introduction","excess_from_recyclate_only",
              "measurements_and_methods_available")
    flags <- stats::setNames(lapply(keys,function(k) e[[k]]),keys)
    .scm_require(all(vapply(flags,function(v) is.null(v) || .ec_bool(v),FALSE)))
    month <- function(s) {
        .scm_require(.eudr_text(s) && grepl("^[0-9]{4}-(0[1-9]|1[0-2])$",s),"ERR_MONTH")
        as.integer(substr(s,1,4))*12L+as.integer(substr(s,6,7))
    }
    totals <- list()
    if(.eudr_text(e$last_control_month) && .eudr_text(e$furnace_id)) {
        last <- month(e$last_control_month)
        .scm_require(.scm_day(paste0(e$last_control_month,"-01"))<=at,"ERR_MONTH")
        for(r in .ec_named(e$monthly_controls)) {
            if(!identical(r$furnace_id,e$furnace_id) || !visible(r)) next
            m <- month(r$month)
            if(last-11L<=m && m<=last && isTRUE(r$representative) && !is.null(r$sample_day)) {
                sampled <- .scm_day(r$sample_day)
                .scm_require(substr(r$sample_day,1,7)==r$month,"ERR_SAMPLE_MONTH")
                if(sampled<=at) {
                    .scm_require(is.null(totals[[r$month]]),"ERR_DUPLICATE_CONTROL")
                    totals[[r$month]] <- .tariff_decimal(r$sum_mg_per_kg)
                }
            }
        }
    }
    duty <- "UNKNOWN"
    if(length(totals)==12L) {
        total <- Reduce(.tariff_sum,totals,init=.tariff_decimal(0))
        duty <- if(.tariff_cmp(total,.tariff_decimal(2400))>0) "TRIGGERED" else "NOT_TRIGGERED"
    }
    reported <- e$required_report_submitted
    .scm_require(is.null(reported) || .ec_bool(reported))
    flags["report_for_window"] <- list(if(duty=="NOT_TRIGGERED") TRUE else if(duty=="TRIGGERED") reported)
    failed <- .p_sort(names(flags)[vapply(flags,identical,FALSE,FALSE)])
    missing <- .p_sort(names(flags)[vapply(flags,is.null,FALSE)])
    list(status=if(length(failed)) "BLOCK" else if(length(missing)) "UNDETERMINED" else "PASS",
         code="GLASS_FURNACE_WINDOW",report_duty=duty,months=length(totals),failed=as.list(failed),missing=as.list(missing))
}

.ppwr_crystal <- function(e,at,cut) {
    if(cut<as.Date("2026-10-28")) return(list(status="UNDETERMINED",code="CRYSTAL_DECISION_UNPUBLISHED"))
    if(at<as.Date("2026-10-29") || at>as.Date("2029-12-31"))
        return(list(status="BLOCK",code="CRYSTAL_DEROGATION_OUTSIDE_WINDOW"))
    keys <- c("annex_i_crystal_category","any_intentional_lead_necessary","surface_barrier",
        "lead_free_transition_measures","producer_permanently_identified","free_return_information",
        "identifiable_channels","controlled_collection","returns_to_original_producer","closed_loop_records_available")
    flags <- stats::setNames(lapply(keys,function(k) e[[k]]),keys)
    .scm_require(all(vapply(flags,function(v) is.null(v) || .ec_bool(v),FALSE)))
    boundary <- as.Date("2028-12-31")
    flags["manufacturing_and_placement_dates"] <- list(if(!is.null(e$melt_day)) {
        melted <- .scm_day(e$melt_day)
        .scm_require(melted<=at,"ERR_MANUFACTURE_AFTER_PLACEMENT")
        if(melted!=boundary || at!=boundary) melted<boundary
    })
    failed <- .p_sort(names(flags)[vapply(flags,identical,FALSE,FALSE)])
    missing <- .p_sort(names(flags)[vapply(flags,is.null,FALSE)])
    list(status=if(length(failed)) "BLOCK" else if(length(missing)) "UNDETERMINED" else "PASS",
         code="CRYSTAL_GLASS",failed=as.list(failed),missing=as.list(missing))
}
