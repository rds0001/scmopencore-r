\name{example_input}
\alias{example_input}
\title{Load Method Example Inputs}
\description{Read a fresh, input-only synthetic record for a public method.}
\usage{example_input(method_id)}
\arguments{\item{method_id}{The stable domain.method identifier such as inventory.eoq.}}
\value{A named list of arguments for the selected function.}
\examples{
do.call(inventory_eoq, example_input("inventory.eoq"))$value
}
