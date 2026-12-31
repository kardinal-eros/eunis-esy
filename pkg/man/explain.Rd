\encoding{UTF-8}
\name{explain}
\alias{explain}
\title{Explain the Assignment of a Plot}
\description{
Shows the expressions of the formulas of a type and their values in a plot.
}
\usage{
explain(x, plot, type)
}
\arguments{
  \item{x}{a value of \code{\link{esy}}.}
  \item{plot}{name of the plot.}
  \item{type}{code of the type. The default is the type of the plot.}
}
\value{
A list with a data frame for each formula of the type. Columns \code{left} and \code{right} are the values that are compared.
}
\examples{
x <- read.esy(system.file("extdata/example.txt", package = "vegsoupESY"))
d <- data.frame(plot = "a", taxon = c("Corylus avellana", "Salix caprea"), cover = c(40, 20))
r <- esy(d, x)
explain(r, "a")
explain(r, "a", "T")
}
