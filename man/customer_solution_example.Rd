\name{customer_solution_example}
\alias{customer_solution_example}
\title{Load the Synthetic Industrial Customer Order}
\description{Reads the packaged input snapshot into native R lists.}
\usage{customer_solution_example()}
\value{A fresh nested list of project orders, materials, receipts, capacity,
    prerequisites and recovery options.}
\examples{
world <- customer_solution_example()
plan_customer_solution(world)$best_recovery
}
