\name{workflow_example}
\alias{workflow_example}
\title{Load Inputs for an End-to-End Workflow}
\description{Read a fresh synthetic case for one commercial or operational decision.}
\usage{workflow_example(workflow_id)}
\arguments{\item{workflow_id}{Identifier W01 through W18. See the installed workflow guide for the matching function.}}
\value{A named list of arguments.}
\examples{
decision <- quote_customer_solution(workflow_example("W01"))
decision$status
}
