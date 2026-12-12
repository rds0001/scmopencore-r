library(scmopencore)
stamp <- list(source="study inventory",valid_from="2025-01-01",known_from="2025-02-01")
date <- "2025-03-01"
profile <- c(stamp,list(id="local",version="1",functional_unit="component",gwp_basis="study-GWP100",
              boundary=list(system=c("housing","board"),board="chip")))
profile$factors <- list(leak=c(stamp,list(unit="KG",value="0.02",gas="G",gwp_basis="study-GWP100")))
profile$gwp_factors <- list(G=c(stamp,list(value=10,gwp_basis="study-GWP100")))
module <- list(id="module",segment="system",phase="assembly",activity=2000,unit="G",factor_id="leak",yield="0.5",
               allocation_basis=list(method="physical",outputs=list(part=3,other=1),product="part"))
chip <- list(id="reading",segment="chip",included_in="module")
calc <- function(rows) emissions_product_footprint(rows,list("system"),2,profile,date,date)
p <- calc(list(module,chip))
stopifnot(p$status=="OK",p$value$kg_co2e=="0.6",p$value$per_unit=="0.3",p$value$included_in$reading=="module")
chip$included_in <- NULL
stopifnot(calc(list(module,chip))$status=="BLOCK")
profile$factors$leak$known_from <- "2026-01-01"
stopifnot(identical(calc(list(module))$value$missing_segments,list("chip","housing")))
org <- c(stamp,list(id="local",version="1",entity="A",consolidation="financial_control"))
r <- list(list(id="input",kind="purchased_goods",purchaser="A",kg_co2e=50,includes=list("ship")),
          list(id="ship",kind="transport",financial_control_entity="B",flow="tier1_to_company",kg_co2e=12),
          list(id="use",kind="transport",financial_control_entity="A",energy="fuel",kg_co2e=2))
classified <- function() emissions_scope_allocate(r,profile=org,as_of=date,known_at=date)
x <- classified()
stopifnot(x$status=="OK",x$value$categories$SCOPE_3_1=="38",x$value$categories$SCOPE_3_4=="12",x$value$categories$SCOPE_1=="2")
r[[2L]]$financial_control_entity <- NULL
stopifnot(classified()$status=="REVIEW",identical(classified()$value$withheld,list("input","ship")))
roles <- c(stamp,list(financial_control_entity="B",flow="tier1_to_company"))
r[[2L]]$role_versions <- list(roles)
stopifnot(classified()$status=="OK")
r[[2L]]$role_versions[[1L]]$known_from <- "2026-01-01"
stopifnot(classified()$status=="REVIEW")
