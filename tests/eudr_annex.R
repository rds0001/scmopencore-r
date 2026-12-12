library(scmopencore)
goods <- function(code,extra=list()) {
    attrs <- utils::modifyList(list(relevant_commodity=TRUE,lifecycle_waste_exclusion=FALSE,
        description_matches=TRUE,sample_exclusion=FALSE,test_exclusion=FALSE),extra)
    observed <- "2024-01-01"
    list(cn_code=code,classification_id="declaration",valid_from=observed,known_from=observed,
         facts=stats::setNames(lapply(names(attrs),function(k) list(id=k,value=attrs[[k]],
                valid_from=observed,known_from=observed)),names(attrs)))
}
check <- function(x,day="2028-01-01",known=day) trade_eudr(list(assessment="annex_i",product=x),day,known)
oil <- goods("29051700",list(medicinal_exclusion=FALSE))
stopifnot(check(oil)$status=="OK")
oil$facts$medicinal_exclusion$value <- TRUE
stopifnot(identical(check(oil)$value$exclusions,list("medicinal_exclusion")),
          identical(check(goods("01023990"))$value$exclusions,list("cattle_subheading")))
chocolate <- goods("18063100")
chocolate$facts$sample_exclusion$known_to <- "2028-01-01"
stopifnot(identical(check(chocolate)$value$missing,list("sample_exclusion")))
stopifnot(check(goods("49019900"),"2025-12-25")$value$source=="32023R1115",
          check(goods("49019900"),"2025-12-26")$value$code=="OUTSIDE_ANNEX",
          check(goods("02062100"),"2027-12-29")$value$code=="BEFORE_ANNEX_APPLICATION",
          check(goods("02062100"),"2027-12-30")$status=="OK",
          check(goods("02062100"),"2027-12-30","2026-09-16")$status=="UNDETERMINED")
trader <- list(id="lot",role="trader",product=goods("09012100"),produced_from="2027-01-01")
result <- trade_eudr(trader,"2027-01-05","2027-01-05")
stopifnot(result$value$annex$commodity=="coffee",result$value$code=="EVENT_TIME_MISSING")
trader$annex_in_scope <- FALSE
stopifnot(trade_eudr(trader,"2027-01-05","2027-01-05")$value$code=="ANNEX_SCOPE_CONFLICT")
