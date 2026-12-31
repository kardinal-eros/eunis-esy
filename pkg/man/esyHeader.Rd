\encoding{UTF-8}
\name{esyHeader}
\alias{esyHeader}
\title{Data of Sites for Expert Systems}
\description{
Prepares the variables of sites used by EUNIS-ESy.
}
\usage{
esyHeader(x, country, ecoreg, dunes, coast, altitude)
}
\arguments{
  \item{x}{an object of class \code{Vegsoup}.}
  \item{country}{English name of the country.}
  \item{ecoreg}{number of the ecoregion (\code{ECO_ID} of Ecoregions2017).}
  \item{dunes}{\code{"Y_DUNES"} or \code{"N_DUNES"}.}
  \item{coast}{\code{"ARC_COAST"}, \code{"ATL_COAST"}, \code{"BAL_COAST"}, \code{"BLA_COAST"}, \code{"MED_COAST"} or \code{"N_COAST"}.}
  \item{altitude}{metres above sea level.}
}
\details{
Each argument can be a single value for all plots, a vector with a value for each plot, or, except for \code{altitude}, polygons of class \code{sf} or the path of a file with polygons. If an argument is missing, a variable of \code{sites(x)} is used, for example \code{altitude} or \code{elevation}. Longitude and latitude are taken from the coordinates of \code{x}.

Polygons need a column with the values: \code{COUNTRY}, \code{NAME_EN} or \code{ADMIN} for countries, \code{ECO_ID} for ecoregions and \code{Coast_EEA} for coasts. Plots outside of the polygons of dunes or coasts get \code{"N_DUNES"} and \code{"N_COAST"}.
}
\value{
A data frame with one row for each plot. Missing values are treated as 0 or as no match by \code{\link{esy}}.
}
\examples{
data(windsfeld)
head(esyHeader(windsfeld, country = "Austria", dunes = "N_DUNES", coast = "N_COAST"))
}
