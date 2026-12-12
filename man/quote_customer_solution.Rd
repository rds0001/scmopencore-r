\name{quote_customer_solution}
\alias{quote_customer_solution}
\title{Build Material- and Capacity-Feasible Customer Offers}
\usage{quote_customer_solution(inputs)}
\arguments{\item{inputs}{A dated bid with common terms, a knowledge-day index and mutually exclusive variants. Each variant specifies quantity and bill of materials, protected stock, dated receipts and commitments, unit prices, expediting cost, evidence and transport activity.}}
\description{Explodes each qualified bill, protects later binding orders, finds the first feasible material day, then schedules factory acceptance and installation against existing bookings and customer windows.}
\details{The status of each variant retains blocked and unknown evidence separately. A common base_variant enables contribution deltas and break-even expediting prices. The front compares date, contribution and transport emissions for options with all three values available.}
\value{An offer comparison with the highest-contribution executable variant, per-material dates, bid economics, transport emissions and a Pareto front.}
