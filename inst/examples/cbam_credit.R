library(scmopencore)

# Dated fictional records illustrate the calculation. The prices and FX are scenario inputs.
observed <- "2027-03-01"
document <- function(id, ...) list(id=id,known_at=observed,...)
certificate <- document("certified-example",opinion="satisfactory",independent=TRUE,language="en",
                        installation_id="plant",commodity_code="25231000",reporting_year=2026L,
                        certified_eur_per_unit=5,operator_report_id="operator-report",
                        verifier_id="independent-verifier",registry_issued=TRUE)
fx <- document("fictional-published-rate",year=2026L,currency="CLP",eur_per_currency="0.002",
               authority="European Commission")
claim <- list(id="tax",scope="direct",mode="actual",jurisdiction="CL",mechanism_id="CL_CARBON_TAX",
              mechanism_type="point_source_tax",payment_kind="statutory",effectively_paid=TRUE,
              payment_evidence=document("payment"),currency="CLP",fx=fx,attributed_gross_per_unit=3000,
              rebates_complete=TRUE,rebates=list(list(id="refund",status="official_due",amount_per_unit=500,
                                                     evidence=document("refund-decision"))))
credit <- list(origin="CL",commodity_code="25231000",installation_id="plant",unit="T",reporting_year=2026L,
               emissions_basis="actual",origin_evidence=document("origin-and-good"),certificate=certificate,claims=list(claim))
args <- list(quantity=2,specific_emissions=2,free_allocation=0,annual_reference_price=50,
             credits=credit,in_scope=TRUE,evidence_complete=TRUE,import_year=2026L,known_at=observed)
result <- do.call(trade_cbam,args)
stopifnot(result$status=="OK",result$value$credit_certificates=="0.2",result$value$net_certificates=="3.8")
print(result$value$credit_trace)
