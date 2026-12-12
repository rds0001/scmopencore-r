# Convert a decimal only at a documented numerical boundary.
.scm_num <- function(x) {
    if (length(x) != 1L || is.logical(x) || !is.atomic(x) || is.na(x) ||
        !(is.numeric(x) || (is.character(x) && grepl("^[+-]?[0-9]+([.][0-9]+)?$", x))))
        .scm_fail()
    number <- as.numeric(x)
    if (!is.finite(number)) .scm_fail()
    number
}

.scm_text <- function(x) {
    if (length(x) != 1L || !is.finite(x)) .scm_fail()
    if (x == 0) return("0")
    format(x, scientific = FALSE, trim = TRUE, digits = 15)
}

.scm_fail <- function(code = "ERR_INVALID_INPUT") {
    stop(structure(list(message = code, call = NULL, code = code),
                   class = c("scm_input_error", "error", "condition")))
}

.scm_require <- function(condition, code = "ERR_INVALID_INPUT") {
    if (!isTRUE(condition)) .scm_fail(code)
}

.scm_nonnegative <- function(x) {
    x <- .scm_num(x)
    .scm_require(x >= 0)
    x
}

.scm_positive <- function(x) {
    x <- .scm_num(x)
    .scm_require(x > 0)
    x
}

.scm_canonical <- function(x) {
    if (!is.list(x) || is.data.frame(x)) return(x)
    if (!is.null(names(x))) x <- x[order(enc2utf8(names(x)), method = "radix")]
    lapply(x, .scm_canonical)
}

.scm_result <- function(method_id, inputs, value = list(), status = "OK", units = NULL,
                        code = NULL, limits = character(), context = NULL) {
    raw <- jsonlite::toJSON(.scm_canonical(inputs), auto_unbox = TRUE, null = "null",
                            digits = NA, na = "null", force = TRUE)
    diagnostics <- list()
    if (!is.null(code)) {
        value$code <- code
        diagnostics <- list(list(code = code, severity = if (status == "ERROR") "error" else "info",
                                 message = tolower(gsub("_", " ", code, fixed = TRUE))))
    }
    ctx <- list(as_of = NULL, known_at = NULL, scenario_id = NULL)
    ctx[names(context)] <- context
    for (field in c("as_of", "known_at")) {
        if (is.numeric(ctx[[field]]) && length(ctx[[field]]) == 1L)
            ctx[[field]] <- paste0("DAY_", ctx[[field]])
    }
    profile <- inputs[["profile", exact=TRUE]]
    revision <- if (is.list(profile)) profile$version else profile
    sources <- if (is.list(profile) && !is.null(profile$source)) list(profile$source) else list()
    if (method_id=="trade.origin" && identical(profile,"EU_UK_TCA_ELECTRICAL_2025"))
        sources <- list("https://eur-lex.europa.eu/legal-content/EN/TXT/?uri=CELEX:22021A0430(01)",
                        "https://eur-lex.europa.eu/eli/dec/2024/2837/corrigendum/2025-01-29/oj")
    if (method_id=="trade.product_restrictions" && is.list(inputs$profile) && identical(inputs$profile$kind,"ppwr_packaging_metals")) {
        revision <- "32025R0040-Art5.4/32009D0292/32001D0171/32026D1948"
        sources <- c(sources,list("https://eur-lex.europa.eu/eli/reg/2025/40/oj",
                                 "https://eur-lex.europa.eu/eli/dec/2001/171/oj","https://eur-lex.europa.eu/eli/dec/2009/292/oj",
                        "https://eur-lex.europa.eu/eli/dec_del/2026/1948/oj"))
    }
    if (method_id=="trade.product_restrictions" && is.list(inputs$profile) && identical(inputs$profile$kind,"ppwr_food_contact_pfas")) {
        revision <- "32025R0040-Art5.5"
        sources <- c(sources,list("https://eur-lex.europa.eu/eli/reg/2025/40/oj"))
    }
    if (method_id=="trade.product_restrictions" && is.list(inputs$profile) && identical(inputs$profile$kind,"eee_weight")) {
        revision <- "32017R0699-Art2a"
        sources <- c(sources,list("https://eur-lex.europa.eu/eli/reg_impl/2017/699/oj/eng"))
    }
    if (method_id=="trade.product_restrictions" && is.list(inputs$profile) && identical(inputs$profile$kind,"reach_article_33_recipient")) {
        revision <- "02006R1907-20260622-Art33.1"
        sources <- c(sources,list("https://eur-lex.europa.eu/eli/reg/2006/1907/2026-06-22/eng",
                                 "https://eur-lex.europa.eu/legal-content/EN/TXT/?uri=CELEX:62014CJ0106"))
    }
    if (method_id=="trade.product_restrictions" && is.list(inputs$profile) && identical(inputs$profile$kind,"rohs_annex_ii")) {
        revision <- "02011L0065-20260701-Annex-II"
        sources <- c(sources,list("https://eur-lex.europa.eu/eli/dir/2011/65/2026-07-01/eng"))
    }
    if (method_id == "trade.cbam_free_allocation") {
        revision <- "32025R2620/32026D1862-2026"
        sources <- list("https://eur-lex.europa.eu/eli/reg_impl/2025/2620/oj",
                        "https://eur-lex.europa.eu/eli/dec_impl/2026/1862/oj",
                        "https://eur-lex.europa.eu/eli/dir/2003/87/2024-03-01/eng",
                        "https://eur-lex.europa.eu/eli/reg_impl/2025/2547/oj",
                        "https://eur-lex.europa.eu/eli/reg_impl/2026/1740/oj")
    }
    if (method_id == "trade.cbam_default") {
        revision <- "32026R1740-Annex-I"
        sources <- list("https://eur-lex.europa.eu/eli/reg_impl/2026/1740/oj")
    }
    if (method_id == "trade.cbam_certificate_price") {
        revision <- "EC-CBAM-prices-2026-12-07"
        sources <- list("https://taxation-customs.ec.europa.eu/carbon-border-adjustment-mechanism/price-cbam-certificates_en")
    }
    if (method_id == "trade.eudr") {
        revision <- "02023R1115-20260918"
        sources <- list("https://eur-lex.europa.eu/eli/reg/2023/1115/2026-09-18/eng")
        tx <- inputs$transaction
        if (is.list(tx)) {
            benchmark <- identical(tx$assessment,"country_benchmark")
            declaration <- if(is.list(tx$facts)) tx$facts$low_risk_country
            if (benchmark || (is.list(declaration) && identical(declaration$source,"32025R1093"))) {
                if (benchmark) {
                    revision <- "32025R1093"
                    sources <- list()
                }
                sources <- c(sources,list("https://eur-lex.europa.eu/eli/reg_impl/2025/1093/oj/eng",
                          "https://green-forum.ec.europa.eu/countries-and-partnerships/country-classification-list_en"))
            }
        }
    }
    if (method_id == "trade.cbam") {
        revision <- "EU-2026-2498-OJ-2026-11-16"
        sources <- list("http://data.europa.eu/eli/reg_impl/2026/2498/oj")
    }
    if (method_id == "trade.cbam" && !is.null(inputs$free_allocation) && is.list(inputs$free_allocation)) {
        sources <- c(sources,list("https://eur-lex.europa.eu/eli/reg_impl/2025/2620/oj",
                                  "https://eur-lex.europa.eu/eli/dec_impl/2026/1862/oj",
                                  "https://eur-lex.europa.eu/eli/reg_impl/2026/1740/oj"))
    }
    if (method_id == "trade.cbam_scope" || (method_id == "trade.cbam" && !is.null(inputs$annual_scope))) {
        sources <- c(sources,list("http://data.europa.eu/eli/reg/2025/2083/oj"))
        if (method_id == "trade.cbam_scope") revision <- "EU-2025-2083-ANNEX-VII-2026"
    }
    list(method_id = method_id, method_version = "1", status = status, value = value,
         units = units, context = ctx, provenance = list(
             input_sha256 = digest::digest(as.character(raw), algo = "sha256", serialize = FALSE),
             ruleset_version = revision, code_version = "0.1.0", sources = sources),
         diagnostics = diagnostics, limits = as.list(limits))
}

.scm_calculate <- function(method_id, inputs, expression, units = NULL, limits = character()) {
    force(inputs)
    answer <- tryCatch(expression, scm_input_error = function(e) list(status = "ERROR", code = e$code))
    status <- if (is.null(answer$status)) "OK" else answer$status
    code <- answer$code
    answer$status <- NULL
    answer$code <- NULL
    .scm_result(method_id, inputs, answer, status, units, code, limits,
                context = inputs[intersect(names(inputs), c("as_of", "known_at", "scenario_id"))])
}

customer_solution_example <- function() {
    jsonlite::fromJSON(system.file("extdata", "customer_solution.json", package = "scmopencore",
                                  mustWork = TRUE), simplifyVector = FALSE)
}

example_input <- function(method_id) {
    examples <- jsonlite::read_json(system.file("extdata","method_examples.json",
                                               package="scmopencore",mustWork=TRUE))
    if (length(method_id)!=1L || !is.character(method_id) || !(method_id %in% names(examples)))
        stop("Unknown method_id.")
    examples[[method_id]]
}

workflow_example <- function(workflow_id) {
    path <- system.file("extdata","workflow_examples.json",package="scmopencore",mustWork=TRUE)
    cases <- jsonlite::fromJSON(path,simplifyVector=FALSE)
    if (length(workflow_id)!=1L || !(workflow_id %in% names(cases))) stop("Expected W01 through W18.")
    cases[[workflow_id]]
}
