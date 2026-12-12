# scmopencore · Supply chain planning in R

[![R CI](https://github.com/rds0001/scmopencore-r/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/rds0001/scmopencore-r/actions/workflows/ci.yml)

Can you promise a delivery date, and what will it cost to keep it? **scmopencore** connects demand forecasts, materials, capacity and customer commitments. Compare feasible plans by delivery date, contribution margin, peak funding and carbon emissions.

Run offline in R on your own data or bundled industrial examples. The Python and R packages run independently and accept the same JSON example records.

## Should you pay for faster delivery?

Install jsonlite, digest and lpSolve in R 4.1 or later. From the parent of the source directory, run `R CMD INSTALL scmopencore-r`.

```r
library(scmopencore)
bid <- evaluate_bid(bid_example())
offer <- bid$options[[bid$best_option]]
offer[c("install_finish", "min_offer_price", "peak_funding")]
```

In this example, paying EUR 60 for earlier materials brings acceptance forward from day 13 to day 8. The team can use a two-day installation window and avoid EUR 100 in delay damages. **Contribution increases by EUR 40.** The accelerated bid needs EUR 260 in peak funding.

## What you can calculate

| Decision | Methods and outputs |
| --- | --- |
| Forecast demand and plan stock | ETS, ARIMA, intermittent demand, rolling backtests, safety stock and replenishment |
| Quote and schedule orders | Bills of materials, material requirements planning (MRP), available-to-promise (ATP), capable-to-promise (CTP) and finite capacity scheduling |
| Source and distribute | Supplier allocation, lot sizing, minimum-cost flows, transport and invoice reconciliation |
| Recover from disruptions | Shortage allocation, repair, replacement, scenario comparisons and cash flows |
| Assess environmental and trade exposure | Product and freight CO₂e, EU Carbon Border Adjustment Mechanism (CBAM) costs, deforestation (EUDR) evidence and material restrictions |

## Use your own data

Load a fresh case with `case <- example_input("inventory.eoq")` and run `do.call(inventory_eoq, case)`. Open the installed examples with `file.show(system.file("guide", "METHOD_GUIDE.md", package = "scmopencore"))`.

The method guide covers 98 core methods plus additional emissions and regulatory calculations. Open `WORKFLOW_GUIDE.md` in the same directory for 18 end-to-end examples. Replace the sample records with your own, preserving units, dates and decimal strings. Check the returned status, assumptions and evidence before acting on a result. Regulatory calculations use dated rules and supplied evidence.

Copyright (C) 2026 RiskDataScience GmbH. GNU AGPL version 3 only. Maintainer Dr. Dimitrios Geromichalos, riskdatascience@web.de.
