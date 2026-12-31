#	data of sites in the form the expert system asks for

#	names of variables, compared without regard to case
.FIELDS <- list(
	"Country" = c("country", "land"),
	"Ecoreg" = c("ecoreg", "ecoreg_wwf", "eco_id", "ecoregion"),
	"Dunes_Bohn" = c("dunes_bohn", "dunes"),
	"Coast_EEA" = c("coast_eea", "coast"),
	"Altitude (m)" = c("altitude (m)", "altitude..m.", "altitude", "elevation"),
	"DEG_LON" = c("deg_lon", "longitude"),
	"DEG_LAT" = c("deg_lat", "latitude"),
	"Dataset" = "dataset"
)

.column <- function (x, field) {
	n <- tolower(names(x))
	i <- match(c(tolower(field), .FIELDS[[field]]), n)
	i <- i[!is.na(i)]
	if (length(i) == 0) return(NULL)
	r <- x[[i[1]]]
	if (is.factor(r)) as.character(r) else r
}

#	values of polygons at the plots
.overlay <- function (pt, y, field, columns) {
	if (is.na(st_crs(pt)) || is.na(st_crs(y))) stop("coordinate reference system is missing", call. = FALSE)
	i <- match(columns, tolower(names(y)))
	i <- i[!is.na(i)]
	if (length(i) == 0) {
		stop("polygons for ", field, " need one of the columns ",
			paste(columns, collapse = ", "), call. = FALSE)
	}
	j <- st_intersects(pt, st_make_valid(st_transform(y, st_crs(pt))))
	j <- vapply(j, function (x) if (length(x) > 0) x[1] else NA_integer_, 1L)
	r <- y[[i[1]]][j]
	if (is.factor(r)) as.character(r) else r
}

esyHeader <- function (x, country, ecoreg, dunes, coast, altitude) {
	if (!inherits(x, "Vegsoup")) stop("need an object of class Vegsoup")
	n <- nrow(x)
	pt <- x@sites # class sf
	s <- st_drop_geometry(pt)
	r <- data.frame(plot = rownames(x))
	
	f <- function (value, field, columns) {
		if (is.null(value)) {
			v <- .column(s, field)
			return(if (is.null(v)) rep(NA, n) else v)
		}
		if (is.character(value) && length(value) == 1 && file.exists(value) && !dir.exists(value))
			value <- st_read(value, quiet = TRUE)
		if (inherits(value, "sf")) {
			#	polygons of dunes have no attributes
			if (field == "Dunes_Bohn" && !any(columns %in% tolower(names(value)))) {
				value$dunes <- "Y_DUNES"
			}
			v <- .overlay(pt, value, field, columns)
			if (field == "Dunes_Bohn") v[is.na(v)] <- "N_DUNES"
			if (field == "Coast_EEA") v[is.na(v)] <- "N_COAST"
			return(v)
		}
		if (!length(value) %in% c(1, n))
			stop("length of ", field, " must be one or the number of plots", call. = FALSE)
		if (is.factor(value)) value <- as.character(value)
		return(rep_len(value, n))
	}
	r$Country <- f(if (!missing(country)) country, "Country",
		c("country", "name_en", "admin", "name_long", "name", "cntr_name", "name_engl"))
	r$Ecoreg <- f(if (!missing(ecoreg)) ecoreg, "Ecoreg", c("ecoreg", "eco_id"))
	r$Dunes_Bohn <- f(if (!missing(dunes)) dunes, "Dunes_Bohn", c("dunes_bohn", "dunes"))
	r$Coast_EEA <- f(if (!missing(coast)) coast, "Coast_EEA", c("coast_eea", "coast"))
	r[["Altitude (m)"]] <- suppressWarnings(as.numeric(f(if (!missing(altitude)) altitude, "Altitude (m)", character(0))))
	
	#	plots without position have coordinates in the vicinity of zero
	r$DEG_LON <- r$DEG_LAT <- NA_real_
	if (!is.na(st_crs(pt))) {
		xy <- st_coordinates(st_transform(pt, 4326))
		i <- is.finite(xy[, 1]) & is.finite(xy[, 2]) & (abs(xy[, 1]) > 0.1 | abs(xy[, 2]) > 0.1)
		r$DEG_LON[i] <- xy[i, 1]
		r$DEG_LAT[i] <- xy[i, 2]
	}
	return(r)
}
