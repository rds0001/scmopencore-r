library(scmopencore)
at <- "2026-12-07"
scope <- list(id="qualified-eu-electrical-sale",version="1",source="scope-assessment-42",
              scope=list(market="EU"),valid_from="2026-07-01",known_from="2026-07-01")
substances <- c("PB","HG","CD","CR_VI","PBB","PBDE","DEHP","BBP","DBP","DIBP")
measurement <- list(unit="mg/kg",lower=0,upper=50,known_from=at,source_ref="lab-report-17")
material <- list(id="plating",basis="homogeneous_material",
                 measurements=stats::setNames(rep(list(measurement),length(substances)),substances))
screen <- trade_product_restrictions(list(market="EU",materials_complete=TRUE,materials=list(material)),
                                     c(scope,list(kind="rohs_annex_ii")),at,at)
stopifnot(screen$status=="PASS")

candidate <- list(name="Example SVHC",source_ref="synthetic-list-entry",included_from=at,known_from=at)
pin <- list(id="pin",basis="article",unit="g",article_g=10,substance_g="0.011",
            substance=candidate$name,known_from=at,source_ref="supplier-BOM-19")
assembly <- list(market="EU",recipient_kind="professional",recipient_id="buyer-6",
                 candidate=candidate,articles_complete=TRUE,articles=list(pin))
duty <- trade_product_restrictions(assembly,c(scope,list(kind="reach_article_33_recipient")),at,at)
stopifnot(duty$status=="REVIEW",duty$value$articles[[1]]$assessment=="INFORMATION_REQUIRED")
print(duty$value$articles[[1]])
