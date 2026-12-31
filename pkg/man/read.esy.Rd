\encoding{UTF-8}
\name{read.esy}
\alias{read.esy}
\alias{print.esy}
\title{Read Expert System Files}
\description{
Reads a text file with an expert system in the language of JUICE and TURBOVEG 3.
}
\usage{
read.esy(file, code = TRUE, encoding = "UTF-8")
}
\arguments{
  \item{file}{path of the file, may be compressed with gzip. If missing, version 2025-10-03 of EUNIS-ESy is used, which is part of the package.}
  \item{code}{logical. Names of types start with a code, as in EUNIS-ESy, where \code{"N15!!Atlantic and Baltic coastal dune grassland"} is one of several formulas of type \code{"N15"}. If \code{FALSE} the whole name is used.}
  \item{encoding}{encoding of the file.}
}
\details{
Several groups combined by \code{|} are treated as a single group with the species of all of them, as described by Bruelheide et al. (2021). \code{NOT} is the same as \code{AND NOT}. A blank missing between an operator and a number is tolerated. Formulas that can't be read raise an error.
}
\value{
A list of class \code{esy} with, among others, items \code{aggregates}, \code{groups}, \code{types} and \code{header}. The latter lists the variables of sites used by formulas and the values that matter.
}
\source{
EUNIS-ESy version 2025-10-03 by M. Chytrý and co-authors, \url{https://zenodo.org/records/16895007}, Creative Commons Attribution 4.0 International. The file is not modified.
}
\seealso{\code{\link{esy}}}
\examples{
x <- read.esy(system.file("extdata/example.txt", package = "vegsoupESY"))
x
x$types
x$header

#	EUNIS
eunis <- read.esy()
eunis
}
