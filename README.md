# SCMOpenCore · Supply chain decision engine for R

[![R CI](https://github.com/rds0001/scmopencore-r/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/rds0001/scmopencore-r/actions/workflows/ci.yml)

**98 core methods · 18 industrial workflows · Offline calculations**

SCMOpenCore is an open-source supply chain decision engine for Python, R and AI agents. Forecast demand, plan production and compare sourcing and delivery options by **margin, working capital, carbon emissions and regulatory exposure**.

**R 4.1+** · `remotes::install_github("rds0001/scmopencore-r")` · [Python package](https://pypi.org/project/scmopencore/)

If needed, install the remotes package with `install.packages("remotes")`. The package runs natively in R with digest, jsonlite and lpSolve.

[Explore 98 methods](https://github.com/rds0001/scmopencore-r/blob/main/inst/guide/METHOD_GUIDE.md) · [Run 18 workflows](https://github.com/rds0001/scmopencore-r/blob/main/inst/guide/WORKFLOW_GUIDE.md)

## Is faster delivery worth EUR 60?

In this industrial bid, earlier materials let the team catch an installation window and avoid EUR 100 in delay damages. **The order finishes five days earlier and earns EUR 40 more.** Run the bundled example to compare both offers.

```r
library(scmopencore)
bid <- evaluate_bid(bid_example())
offer <- bid$options[[bid$best_option]]
bid$best_option  # "EXPRESS"
offer[c("install_finish", "net_improvement")]
```

| Bid | Installation complete | Contribution margin | Peak funding |
| --- | ---: | ---: | ---: |
| Standard | Day 13 | EUR 200 | EUR 300 |
| Express | Day 8 | EUR 240 | EUR 260 |

## What can you decide?

| Decision | Methods and outputs |
| --- | --- |
| How much stock should we hold? | ETS, ARIMA, intermittent demand, rolling backtests, safety stock and multi-echelon inventory optimization |
| Which orders can we promise? | Bills of materials, material requirements planning (MRP), finite capacity scheduling, available-to-promise (ATP) and capable-to-promise (CTP) |
| Where should we buy and ship? | Supplier allocation, landed cost, minimum-cost flows, vehicle routing and load consolidation |
| How should we respond to a disruption? | Shortage allocation, recovery scenarios, spare parts, repair, retrofit and recall tracing |
| What is the financial impact? | Contribution margin, cash flow, peak funding, working capital and lifecycle cost |
| Which environmental and trade risks need review? | Product and freight CO₂e, EU Carbon Border Adjustment Mechanism (CBAM) costs, deforestation (EUDR) evidence and material restrictions |

## Use with your data or an AI agent

Python and R run independently and share JSON examples. Start with a sample input, then replace its records with your own quantities, units and dates. For an AI agent, expose a calculation as a tool and check the returned status before using the result. Regulatory checks depend on dated rules and supplied evidence.

All calculations run locally without API keys, cloud services or a language model. Any agent integration is separate.

Copyright (C) 2026 RiskDataScience GmbH. GNU AGPL version 3 only. Maintainer Dr. Dimitrios Geromichalos, riskdatascience@web.de.
