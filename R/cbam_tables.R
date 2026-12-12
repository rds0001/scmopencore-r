trade_cbam_default <- function(country_table, commodity_code, import_year, known_at) {
    inputs <- as.list(environment())
    compute <- function() {
        if (import_year!=2026 || .scm_day(known_at)<as.Date("2026-08-03"))
            return(list(status="UNDETERMINED",code="RULE_VERSION_UNAVAILABLE"))
        .scm_require(is.character(commodity_code) && length(commodity_code)==1L &&
                     grepl("^[0-9]{8}([0-9]{2})?$",commodity_code),"ERR_CLASSIFICATION")
        path <- system.file("extdata","cbam_defaults.json.gz",package="scmopencore",mustWork=TRUE)
        con <- gzfile(path,"rt",encoding="UTF-8")
        on.exit(close(con))
        tables <- jsonlite::fromJSON(readLines(con,warn=FALSE),simplifyVector=FALSE)$tables
        if (!(country_table %in% names(tables)))
            return(list(status="UNDETERMINED",code="COUNTRY_TABLE_UNQUALIFIED"))
        for (country in unique(c(country_table,"Other Countries and Territories"))) {
            table <- tables[[country]]
            for (n in c(10L,8L,6L,4L)) {
                key <- substr(commodity_code,1L,n)
                row <- table[[key]]
                if (is.null(row)) next
                total <- row[[4L]]
                if (identical(total,"see below"))
                    return(list(status="UNDETERMINED",code="MORE_SPECIFIC_CODE_REQUIRED"))
                if (is.null(total)||total %in% c("","-","N/A","n/a")) break
                markup <- .q(if(identical(row[[1L]],"fertilisers")) "0.01" else "0.10")
                return(list(country_table=country,matched_code=key,sector=row[[1L]],route=row[[5L]],
                            default_total=.q_text(.q(total)),markup=.q_text(markup),
                            specific_emissions=.q_text(.q_mul(.q(total),.q_plus(.q(1),markup)))))
            }
        }
        list(status="UNDETERMINED",code="NO_QUALIFIED_DEFAULT")
    }
    .scm_calculate("trade.cbam_default",inputs,compute(),"tCO2e/T",
                   "Corrected 2026 Annex I defaults for qualified non-electricity goods.")
}

trade_cbam_certificate_price <- function(import_date, known_at) {
    inputs <- as.list(environment())
    compute <- function() {
        day <- .scm_day(import_date)
        known <- .scm_day(known_at)
        quarter <- (as.integer(format(day,"%m"))-1L)%/%3L+1L
        path <- system.file("extdata","cbam_quarterly_prices.json",package="scmopencore",mustWork=TRUE)
        row <- jsonlite::read_json(path)$prices[[paste0(format(day,"%Y"),"-Q",quarter)]]
        if (is.null(row) || .scm_day(row$published)>known)
            return(list(status="UNDETERMINED",code="QUARTER_PRICE_UNAVAILABLE"))
        row
    }
    .scm_calculate("trade.cbam_certificate_price",inputs,compute(),"EUR/certificate")
}
