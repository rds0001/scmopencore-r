library(scmopencore)
# Wooden pallets supplied as merchandise, then used exclusively to carry other goods.
observed <- "2026-10-01"
findings <- c(relevant_commodity=TRUE,description_matches=TRUE,lifecycle_waste_exclusion=FALSE,
              sample_exclusion=FALSE,test_exclusion=FALSE,used_exclusion=FALSE,
              single_use_packing_exclusion=FALSE,reusable_packing_exclusion=FALSE)
facts <- lapply(names(findings),function(k) list(id=paste0("pallet-file-",k),value=unname(findings[k]),
                valid_from=observed,known_from=observed))
product <- list(cn_code="4415 20 20",classification_id="customs-pallet-17",valid_from=observed,
                known_from=observed,facts=stats::setNames(facts,names(findings)))
for (purpose in c(FALSE,TRUE)) {
    product$facts$reusable_packing_exclusion$value <- purpose
    answer <- trade_eudr(list(assessment="annex_i",product=product),"2027-01-03","2027-01-03")
    print(c(answer$status,answer$value$code,answer$value$matched_prefix))
}
