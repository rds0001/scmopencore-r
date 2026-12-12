# Qualify allocated third-country payments and published default carbon prices.
.cr_groups <- lapply(c(
    fuel_tax="AL_CARBON_TAX AR_CARBON_TAX CO_CARBON_TAX IL_CARBON_TAX JP_CARBON_TAX MX_CARBON_TAX TW_CARBON_FEE GB_CARBON_PRICE_SUPPORT",
    point_source_tax="CL_CARBON_TAX RS_CARBON_TAX SG_CARBON_TAX ZA_CARBON_TAX UA_CARBON_TAX",
    baseline_credit="AU_SAFEGUARD CA_AB_TIER CA_BC_OBPS CA_NB_OBPS CA_NL_CPS CA_NS_OBPS CA_ON_EPS CA_SK_OBPS CA_FEDERAL_OBPS IN_CCTS",
    ets="CA_QC_ETS CN_ETS ID_ETS JP_GX_ETS KZ_ETS ME_ETS NZ_ETS KR_ETS TR_ETS GB_ETS US_CA_CAP_INVEST US_OR_CPP US_WA_CAP_INVEST"
), function(s) strsplit(s," ",fixed=TRUE)[[1L]])
.cr_origin_table <- c(
    "AE"="United Arab Emirates",
    "AL"="Albania",
    "AM"="Armenia",
    "AO"="Angola",
    "AR"="Argentina",
    "AU"="Australia",
    "AZ"="Azerbaijan",
    "BA"="Bosnia and Herzegovina",
    "BD"="Bangladesh",
    "BH"="Bahrain",
    "BJ"="Benin",
    "BN"="Brunei",
    "BO"="Bolivia",
    "BR"="Brazil",
    "BY"="Belarus",
    "CA"="Canada",
    "CD"="Congo, Democratic Republic of",
    "CG"="Congo",
    "CI"="Ivory Coast",
    "CL"="Chile",
    "CM"="Cameroon",
    "CN"="China",
    "CO"="Colombia",
    "CR"="Costa Rica",
    "CU"="Cuba",
    "CW"="Cura\u00e7ao",
    "DO"="Dominican Republic",
    "DZ"="Algeria",
    "EC"="Ecuador",
    "EG"="Egypt",
    "ER"="Eritrea",
    "ET"="Ethiopia",
    "GA"="Gabon",
    "GB"="United Kingdom",
    "GE"="Georgia",
    "GH"="Ghana",
    "GQ"="Equatorial Guinea",
    "GT"="Guatemala",
    "HK"="Hong Kong",
    "HN"="Honduras",
    "HT"="Haiti",
    "ID"="Indonesia",
    "IL"="Israel",
    "IN"="India",
    "IQ"="Iraq",
    "IR"="Iran, Islamic Republic of",
    "JM"="Jamaica",
    "JO"="Jordan",
    "JP"="Japan",
    "KE"="Kenya",
    "KG"="Kyrgyzstan",
    "KH"="Cambodia",
    "KP"="North Korea (Democratic People's Republic of Korea)",
    "KR"="Korea, Republic of (South Korea)",
    "KW"="Kuwait",
    "KZ"="Kazakhstan",
    "LA"="Laos",
    "LB"="Lebanon",
    "LK"="Sri Lanka",
    "LR"="Liberia",
    "LY"="Libya",
    "MA"="Morocco",
    "MD"="Moldova, Republic of",
    "ME"="Montenegro",
    "MG"="Madagascar",
    "MK"="North Macedonia",
    "ML"="Mali",
    "MM"="Myanmar",
    "MN"="Mongolia",
    "MR"="Mauritania",
    "MU"="Mauritius",
    "MX"="Mexico",
    "MY"="Malaysia",
    "MZ"="Mozambique",
    "NA"="Namibia",
    "NC"="New Caledonia and dependencies",
    "NE"="Niger",
    "NG"="Nigeria",
    "NI"="Nicaragua",
    "NP"="Nepal",
    "NZ"="New Zealand",
    "OM"="Oman",
    "PA"="Panama",
    "PE"="Peru",
    "PG"="Papua New Guinea",
    "PH"="Philippines",
    "PK"="Pakistan",
    "PY"="Paraguay",
    "QA"="Qatar",
    "RS"="Serbia",
    "RU"="Russian Federation",
    "RW"="Rwanda",
    "SA"="Saudi Arabia",
    "SD"="Sudan",
    "SG"="Singapore",
    "SL"="Sierra Leone",
    "SN"="Senegal",
    "SR"="Suriname",
    "SV"="El Salvador",
    "SY"="Syria",
    "SZ"="Eswatini",
    "TG"="Togo",
    "TH"="Thailand",
    "TJ"="Tajikistan",
    "TM"="Turkmenistan",
    "TN"="Tunisia",
    "TR"="T\u00fcrkiye",
    "TT"="Trinidad and Tobago",
    "TW"="Taiwan",
    "TZ"="Tanzania, United Republic of",
    "UA"="Ukraine",
    "UG"="Uganda",
    "US"="United States",
    "UY"="Uruguay",
    "UZ"="Uzbekistan",
    "VE"="Venezuela",
    "VN"="Viet Nam",
    "YE"="Yemen",
    "ZA"="South Africa",
    "ZM"="Zambia",
    "ZW"="Zimbabwe"
)
.cr_territories <- strsplit("AD AE AF AG AI AL AM AO AQ AR AS AT AU AW AX AZ BA BB BD BE BF BG BH BI BJ BL BM BN BO BQ BR BS BT BV BW BY BZ CA CC CD CF CG CH CI CK CL CM CN CO CR CU CV CW CX CY CZ DE DJ DK DM DO DZ EC EE EG EH ER ES ET FI FJ FK FM FO FR GA GB GD GE GF GG GH GI GL GM GN GP GQ GR GS GT GU GW GY HK HM HN HR HT HU ID IE IL IM IN IO IQ IR IS IT JE JM JO JP KE KG KH KI KM KN KP KR KW KY KZ LA LB LC LI LK LR LS LT LU LV LY MA MC MD ME MF MG MH MK ML MM MN MO MP MQ MR MS MT MU MV MW MX MY MZ NA NC NE NF NG NI NL NO NP NR NU NZ OM PA PE PF PG PH PK PL PM PN PR PS PT PW PY QA RE RO RS RU RW SA SB SC SD SE SG SH SI SJ SK SL SM SN SO SR SS ST SV SX SY SZ TC TD TF TG TH TJ TK TL TM TN TO TR TT TV TW TZ UA UG UM US UY UZ VA VC VE VG VI VN VU WF WS XK YE YT ZA ZM ZW"," ",fixed=TRUE)[[1L]]
.cr_eu <- strsplit("AT BE BG HR CY CZ DE DK EE ES FI FR GR HU IE IT LT LU LV MT NL PL PT RO SE SI SK"," ",fixed=TRUE)[[1]]
.cr_check <- function(test, code, status="UNDETERMINED") {
    if (!isTRUE(test)) stop(structure(list(message=code,call=NULL,code=code,status=status),
                                      class=c("scm_credit_evidence","error","condition")))
}
.cr_text <- function(x) is.character(x) && length(x)==1L && !is.na(x) && nzchar(trimws(x))
.cr_evidence <- function(r,when,code,status="UNDETERMINED") {
    .cr_check(is.list(r) && .cr_text(r$id) && .cr_text(r$known_at) && .scm_day(r$known_at)<=when,code,status)
    if (!is.null(r$withdrawn_at)) .cr_check(.scm_day(r$withdrawn_at)>when,code,status)
    r
}
.cr_rebate <- function(r,when) {
    status <- r$status
    .cr_check(.cr_text(status) && status!="unknown","REBATE_UNQUANTIFIED")
    ev <- .cr_evidence(r$evidence,when,"REBATE_EVIDENCE_MISSING")
    if (status=="waived") {
        .cr_check(isTRUE(ev$formal_authority_confirmation),"REBATE_EVIDENCE_MISSING")
        return(.q(0))
    }
    if (status=="already_reflected") return(.q(0))
    if (status=="decarbonisation_subsidy") {
        fields <- c("funded_by_mechanism","statutory_reduction_objective","verified_before_after",
                    "all_installations_eligible","application_required","public_decision_and_amount",
                    "reduction_or_concrete_measures")
        checks <- lapply(fields,function(k) r$conditions[[k]])
        if (all(vapply(checks,isTRUE,FALSE))) return(.q(0))
        .cr_check(any(vapply(checks,identical,FALSE,FALSE)),"SUBSIDY_DEROGATION_UNQUALIFIED")
    } else .scm_require(status %in% c("received","official_due","maximum_due"),"ERR_REBATE_STATUS")
    .cr_check(!is.null(r$amount_per_unit),"REBATE_UNQUANTIFIED")
    .q_nonnegative(r$amount_per_unit)
}

.cr_attributed <- function(r,when) {
    a <- r$attribution
    if (is.null(a)) {
        .cr_check(!is.null(r$attributed_gross_per_unit),"ATTRIBUTED_PRICE_MISSING")
        return(list(gross=.q_nonnegative(r$attributed_gross_per_unit)))
    }
    .scm_require(is.null(r$attributed_gross_per_unit),"ERR_DOUBLE_ATTRIBUTION")
    .cr_check(r$scope %in% c("direct","indirect"),"ATTRIBUTION_SCOPE_UNQUALIFIED","REVIEW")
    ev <- .cr_evidence(a$evidence,when,"ATTRIBUTION_EVIDENCE_MISSING")
    fields <- c("attributed_tco2e_per_unit","rebated_tco2e_per_unit","price_local_per_tco2e","refund_local_per_tco2e")
    .cr_check(all(fields %in% names(a)) && !any(vapply(a[fields],is.null,FALSE)),"ATTRIBUTED_PRICE_MISSING")
    v <- lapply(a[fields],.q_nonnegative)
    tonnes <- .q_plus(v[[1]],v[[2]],-1)
    rate <- .q_plus(v[[3]],v[[4]],-1)
    .cr_check(tonnes[1]>=0 && rate[1]>=0,"REBATES_EXCEED_ATTRIBUTED_PRICE","BLOCK")
    list(gross=.q_mul(tonnes,rate),trace=list(evidence_id=ev$id,priced_tco2e_per_unit=.q_text(tonnes),
                                            net_local_per_tco2e=.q_text(rate)))
}

.cr_actual <- function(r,p,when) {
    .cr_check(p$emissions_basis=="actual","ACTUAL_CREDIT_REQUIRES_ACTUAL_EMISSIONS","BLOCK")
    if (length(r$payment_kind) && r$payment_kind %in% c("compliance_credit","domestic_credit","international_credit"))
        .cr_check(FALSE,"COMPLIANCE_OPTION_ALLOCATION_REQUIRED","REVIEW")
    .cr_check(identical(r$payment_kind,"statutory") && !identical(r$effectively_paid,FALSE),"PAYMENT_NOT_ELIGIBLE","BLOCK")
    .cr_check(isTRUE(r$effectively_paid),"PAYMENT_EVIDENCE_MISSING")
    receipt <- .cr_evidence(r$payment_evidence,when,"PAYMENT_EVIDENCE_MISSING")
    j <- r$jurisdiction
    .cr_check(.cr_text(j) && j %in% .cr_territories && !j %in% .cr_eu,"THIRD_COUNTRY_PAYMENT_UNQUALIFIED")
    .cr_check(!isTRUE(r$export_only) && (is.null(r$covers_embedded_emissions) || isTRUE(r$covers_embedded_emissions)),
              "PAYMENT_NOT_ELIGIBLE","BLOCK")
    targets <- list(jurisdiction=j,currency=r$currency,reporting_year=p$reporting_year)
    for (k in intersect(names(targets),names(receipt)))
        .cr_check(isTRUE(receipt[[k]]==targets[[k]]),"PAYMENT_EVIDENCE_CONFLICT","BLOCK")
    if (j!=p$origin) .cr_evidence(r$jurisdiction_evidence,when,"THIRD_COUNTRY_PAYMENT_UNQUALIFIED")
    id <- r$mechanism_id
    kind <- r$mechanism_type
    .cr_check(.cr_text(id) && .cr_text(kind),"MECHANISM_ASSESSMENT_REQUIRED","REVIEW")
    .cr_check(kind %in% names(.cr_groups),"PAYMENT_NOT_ELIGIBLE","BLOCK")
    listed <- id %in% unlist(.cr_groups,use.names=FALSE)
    if (listed) {
        .cr_check(id %in% .cr_groups[[kind]] && j==substr(id,1L,2L),"MECHANISM_CLASSIFICATION_CONFLICT","BLOCK")
    } else {
        assessment <- .cr_evidence(r$assessment,when,"MECHANISM_ASSESSMENT_REQUIRED","REVIEW")
        .cr_check(!identical(assessment$qualified,FALSE),"PAYMENT_NOT_ELIGIBLE","BLOCK")
        .cr_check(isTRUE(assessment$qualified),"MECHANISM_ASSESSMENT_REQUIRED","REVIEW")
    }
    .cr_check(isTRUE(r$rebates_complete) && !is.null(r$rebates) && is.list(r$rebates),"REBATE_COVERAGE_UNKNOWN")
    allocation <- .cr_attributed(r,when)
    gross <- allocation$gross
    rebates <- stats::setNames(list(),character())
    for (reb in r$rebates) {
        key <- .p_id(reb$id)
        .scm_require(!key %in% names(rebates),"ERR_DUPLICATE_REBATE")
        rebates[[key]] <- .cr_rebate(reb,when)
    }
    total <- Reduce(.q_plus,rebates,init=.q(0))
    .cr_check(.q_cmp(total,gross)<=0,"REBATES_EXCEED_ATTRIBUTED_PRICE","BLOCK")
    currency <- r$currency
    .cr_check(.cr_text(currency) && grepl("^[A-Z]{3}$",currency),"CURRENCY_UNQUALIFIED")
    rate <- .q(1)
    fx_id <- NULL
    if (currency!="EUR") {
        fx <- .cr_evidence(r$fx,when,"COMMISSION_FX_UNAVAILABLE")
        .cr_check(isTRUE(fx$year==p$reporting_year) && identical(fx$currency,currency) &&
                  identical(fx$authority,"European Commission") && !is.null(fx$eur_per_currency),"COMMISSION_FX_UNAVAILABLE")
        rate <- .q_nonnegative(fx$eur_per_currency)
        .scm_require(rate[1]>0)
        fx_id <- fx$id
    } else .scm_require(is.null(r$fx),"ERR_EUR_RECONVERSION")
    price <- .q_mul(.q_plus(gross,total,-1),rate)
    trace <- list(mechanism_id=id,annex_ii_listed=listed,jurisdiction=j,currency=currency,
                  gross_per_unit=.q_text(gross),rebates_per_unit=.q_text(total),
                  rebate_amounts=lapply(rebates,.q_text),eur_per_currency=.q_text(rate),
                  fx_id=fx_id,payment_id=receipt$id,eur_per_unit=.q_text(price))
    trace$payment_known_at <- receipt$known_at
    trace$rebate_evidence <- stats::setNames(lapply(r$rebates,function(x)
        list(status=x$status,id=x$evidence$id,known_at=x$evidence$known_at)),names(rebates))
    if (!listed) trace$assessment_id <- assessment$id
    if (!is.null(fx_id)) trace$fx_known_at <- fx$known_at
    if (!is.null(allocation$trace)) trace$attribution <- allocation$trace
    list(price=price,trace=trace)
}

.cr_default <- function(r,p,when) {
    pub <- .cr_evidence(r$publication,when,"DEFAULT_CARBON_PRICE_UNAVAILABLE")
    .cr_check(substr(pub$known_at,1L,4L)>="2027" && identical(pub$authority,"European Commission") &&
              isTRUE(pub$year==p$reporting_year) && isTRUE(pub$net_of_rebates) &&
              !is.null(pub$eur_per_tco2e),"DEFAULT_CARBON_PRICE_UNAVAILABLE")
    country <- if(is.null(r$component_origin)) p$origin else r$component_origin
    cn <- if(is.null(r$component_commodity_code)) p$commodity_code else r$component_commodity_code
    if (country!=p$origin || cn!=p$commodity_code) {
        .cr_check(startsWith(r$scope,"precursor:"),"DEFAULT_PRICE_SCOPE_MISMATCH","BLOCK")
        .cr_evidence(r$component_evidence,when,"COMPONENT_ORIGIN_UNQUALIFIED")
    }
    .cr_check(identical(pub$country,country) && identical(pub$commodity_code,cn),"DEFAULT_PRICE_SCOPE_MISMATCH","BLOCK")
    .cr_check(!is.null(r$specific_emissions),"CREDIT_INTENSITY_MISSING")
    part <- .q_nonnegative(r$specific_emissions)
    price <- .q_nonnegative(pub$eur_per_tco2e)
    list(price=price,part=part,trace=list(publication_id=pub$id,publication_date=pub$known_at,
                          eur_per_tco2e=.q_text(price),specific_emissions=.q_text(part)))
}

.cr_qualified <- function(p,unit,when,import_year,good=NULL) {
    origin <- p$origin
    cn <- p$commodity_code
    year <- p$reporting_year
    ev <- .cr_evidence(p$origin_evidence,when,"GOODS_ORIGIN_UNQUALIFIED")
    .cr_check(.cr_text(origin) && origin %in% .cr_territories && !origin %in% .cr_eu &&
              .cr_text(cn) && grepl("^[0-9]{8}([0-9]{2})?$",cn),"GOODS_ORIGIN_UNQUALIFIED")
    .cr_check(length(year)==1L && is.numeric(year) && year==floor(year) && year<=import_year &&
              identical(p$unit,unit) && length(p$emissions_basis)==1L && p$emissions_basis %in% c("actual","default"),
              "CREDIT_GOOD_UNQUALIFIED")
    .cr_check((substr(cn,1L,8L)=="27160000")==(unit=="MWH"),"CREDIT_GOOD_MISMATCH","BLOCK")
    targets <- list(origin=origin,commodity_code=cn,installation_id=p$installation_id)
    for (k in intersect(names(targets),names(ev)))
        .cr_check(identical(ev[[k]],targets[[k]]),"GOODS_ORIGIN_CONFLICT","BLOCK")
    if (!is.null(good)) {
        y <- if(is.null(good$reporting_year)) 2026L else good$reporting_year
        .cr_check(substr(good$commodity_code,1L,8L)==substr(cn,1L,8L) && y==year &&
              (is.null(good$mode) || good$mode==p$emissions_basis) && (is.null(good$origin) || good$origin==origin),
              "CREDIT_GOOD_MISMATCH","BLOCK")
    }
    if (!is.null(good) && identical(good$mode,"default")) {
        table <- if(origin %in% names(.cr_origin_table)) unname(.cr_origin_table[origin]) else "Other Countries and Territories"
        .cr_check(identical(good$country_table,table),"CREDIT_GOOD_MISMATCH","BLOCK")
    }
    .cr_check(is.list(p$claims) && length(p$claims)>0,"CREDIT_CLAIMS_MISSING")
    entries <- list()
    actual <- defaults <- list()
    scopes <- character()
    seen <- list()
    for (r in p$claims) {
        k <- .p_id(r$id)
        scope <- .p_id(r$scope)
        .scm_require(!k %in% names(entries),"ERR_DUPLICATE_ID")
        .scm_require(scope %in% c("total","direct","indirect") || grepl("^precursor:.+",scope),"ERR_CREDIT_SCOPE")
        if (scope=="indirect" && (substr(cn,1L,2L) %in% c("72","73","76") || substr(cn,1L,8L)=="28041000"))
            .cr_check(FALSE,"INDIRECT_EMISSIONS_EXCLUDED","BLOCK")
        if (identical(r$mode,"actual")) {
            a <- .cr_actual(r,p,when)
            prior <- seen[[r$mechanism_id]]
            .cr_check(!scope %in% prior && !scope %in% names(defaults) && !"total" %in% names(defaults) &&
                      (scope!="total" || !length(defaults)) && !"total" %in% prior && (scope!="total" || !length(prior)),
                      "OVERLAPPING_CREDIT_SCOPE","BLOCK")
            seen[[r$mechanism_id]] <- c(prior,scope)
            actual[[scope]] <- if(is.null(actual[[scope]])) a$price else .q_plus(actual[[scope]],a$price)
        } else {
            .scm_require(identical(r$mode,"default"),"ERR_CREDIT_MODE")
            .cr_check(p$emissions_basis!="default" || scope=="total","DEFAULT_PRICE_SCOPE_MISMATCH","BLOCK")
            .cr_check(!scope %in% scopes && !"total" %in% scopes && (scope!="total" || !length(scopes)),
                      "OVERLAPPING_CREDIT_SCOPE","BLOCK")
            a <- .cr_default(r,p,when)
            defaults[[scope]] <- a
        }
        scopes <- unique(c(scopes,scope))
        entries[[k]] <- c(list(scope=scope,mode=r$mode),a$trace)
    }
    if ("total" %in% names(actual)) actual <- list(total=Reduce(.q_plus,actual,init=.q(0)))
    rows <- c(lapply(names(actual),function(s) list(id=s,scope=s,mode="actual",price=.q_text(actual[[s]]))),
              lapply(names(defaults),function(s) list(id=s,scope=s,mode="default",price=.q_text(defaults[[s]]$price),
                                                       specific_emissions=.q_text(defaults[[s]]$part))))
    cert_id <- NULL
    if (length(actual)) {
        cert <- .cr_evidence(p$certificate,when,"CARBON_PRICE_CERTIFICATE_UNAVAILABLE")
        .cr_check(!identical(cert$opinion,"unsatisfactory"),"CARBON_PRICE_REPORT_UNSATISFACTORY","BLOCK")
        .cr_check(identical(cert$opinion,"satisfactory") && isTRUE(cert$independent) && identical(cert$language,"en") &&
                  .cr_text(cert$operator_report_id) && .cr_text(cert$verifier_id),"CARBON_PRICE_CERTIFICATE_UNAVAILABLE")
        .cr_check(.cr_text(p$installation_id) && identical(cert$installation_id,p$installation_id) &&
                  identical(cert$commodity_code,cn) && isTRUE(cert$reporting_year==year),"CERTIFICATE_SCOPE_MISMATCH","BLOCK")
        issued <- if(is.null(cert$issued_on)) .scm_day(cert$known_at) else .scm_day(cert$issued_on)
        .cr_check(issued<=.scm_day(cert$known_at),"CERTIFICATE_DATE_CONFLICT","BLOCK")
        if (issued>=as.Date("2027-02-01")) .cr_check(isTRUE(cert$registry_issued),"REGISTRY_CERTIFICATE_UNAVAILABLE")
        inc <- unlist(cert$included_default_scopes,use.names=FALSE)
        .scm_require(!anyDuplicated(inc) && all(inc %in% names(defaults)),"ERR_CERTIFIED_SCOPE")
        price <- Reduce(.q_plus,actual,init=.q(0))
        for (s in inc) price <- .q_plus(price,.q_mul(defaults[[s]]$part,defaults[[s]]$price))
        .cr_check(!is.null(cert$certified_eur_per_unit),"CARBON_PRICE_CERTIFICATE_UNAVAILABLE")
        .cr_check(.q_cmp(price,.q_nonnegative(cert$certified_eur_per_unit))==0,"CERTIFIED_PRICE_MISMATCH","BLOCK")
        cert_id <- cert$id
    }
    list(rows=rows,trace=list(origin=origin,commodity_code=cn,reporting_year=year,origin_evidence_id=ev$id,origin_known_at=ev$known_at,
                              certificate_id=cert_id,claims=entries,source="http://data.europa.eu/eli/reg_impl/2026/2498/oj"))
}
