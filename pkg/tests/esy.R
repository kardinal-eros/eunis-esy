#	classification with a small expert system

require(vegsoupESY)

fails <- function (x, text) {
	r <- try(x, silent = TRUE)
	inherits(r, "try-error") && grepl(text, r)
}
f <- system.file("extdata/example.txt", package = "vegsoupESY")
x <- read.esy(f)
stopifnot(identical(x$types$type, c("T", "Sa", "Sb", "Ra", "Ra", "Rb")))
stopifnot(identical(x$types$priority, c(4L, 3L, 3L, 2L, 2L, 2L)))
stopifnot(length(x$groups) == 4, setequal(names(x$header), c("Altitude (m)", "Country")))

#	names
m <- matchTaxa(c("Betula carpatica", "Betula pubescens s.str.", "Betula pubescens agg.",
	"Picea abies ssp. abies", "Picea sp.", "Picea abies \u00d7 obovata", "Salix caprea", "Cynosurus foo"), x,
	synonyms = data.frame(taxon = "Cynosurus foo", esy = "Cynosurus cristatus"))
stopifnot(identical(m$esy, c(rep("Betula pubescens aggr.", 3), "Picea abies", NA, NA, "Salix caprea", "Cynosurus cristatus")))
stopifnot(identical(as.character(m$match),
	c("exact", "spelling", "aggregate", "species", "none", "none", "exact", "synonym")))

obs <- rbind(
	data.frame(plot = "a", taxon = c("Picea abies", "Corylus avellana"), cover = c(30, 80)),
	#	two layers: 1 - 0.8 * 0.9 = 0.28
	data.frame(plot = "b", taxon = c("Betula carpatica", "Betula carpatica", "Trifolium repens"), cover = c(20, 10, 5)),
	data.frame(plot = "c", taxon = c("Corylus avellana", "Salix caprea", "Poa sp."), cover = c(40, 20, 10)),
	data.frame(plot = "d", taxon = c("Salix caprea", "Poa sp."), cover = c(40, 10)),
	#	sums of square roots: 2 + 2 and 3, sums of covers would be 8 and 9
	data.frame(plot = "e", taxon = c("Arrhenatherum elatius", "Trisetum flavescens", "Trifolium repens"), cover = c(4, 4, 9)),
	data.frame(plot = "f", taxon = c("Arrhenatherum elatius", "Trifolium repens"), cover = c(4, 9)),
	#	too high, but Austria
	data.frame(plot = "g", taxon = c("Arrhenatherum elatius", "Trisetum flavescens"), cover = c(4, 4)),
	data.frame(plot = "h", taxon = "Arrhenatherum elatius", cover = 50),
	data.frame(plot = "i", taxon = "Poa sp.", cover = 50))
h <- data.frame(plot = c(letters[1:9], "j"), altitude = c(rep(500, 6), 1500, 1500, 500, 500),
	country = "Austria")
sites <- h
r <- esy(obs, x, h, verbose = FALSE)
stopifnot(identical(types(r), setNames(c("T", "T", "Sa", "Sb", "Ra", "Rb", "Ra", "?", "?", "?"), h$plot)))
stopifnot(r$classification$all[1] == "T", sum(r$missing) == 0)

#	ties
y <- x
y$types$priority[] <- 1
stopifnot(types(esy(data.frame(plot = 1, taxon = c("Corylus avellana", "Trifolium repens"),
	cover = c(50, 5)), y, verbose = FALSE)) == "+")

#	missing data of sites
stopifnot(identical(esy(obs, x, verbose = FALSE)$missing, c("Altitude (m)" = 9L, Country = 9L)))

e <- explain(r, "c")
stopifnot(length(e) == 1, identical(e[[1]]$result, c(TRUE, TRUE, FALSE)))
stopifnot(length(explain(r, "a", "Ra")) == 2, fails(explain(r, "i"), "not assigned"))
stopifnot(fails(esy(transform(obs, cover = 200), x), "percentages"))

#	formulas that can't be read
g <- function (from, to) {
	t <- tempfile()
	writeLines(sub(from, to, readLines(f), fixed = TRUE), t)
	read.esy(t)
}
stopifnot(fails(g("<#TC Trees GR 25>", "<#TC Trees GR 25> XOR"), "can't read formula of type T"))
stopifnot(fails(g("<#TC Trees GR 25>", "(<#TC Trees GR 25>"), "can't read formula of type T"))
stopifnot(fails(g("<##Q +01 Pasture>", "<##Q +01 Foo>"), "not in section 2"))
stopifnot(fails(g("<#TC Trees GR 25>", "<#XX Trees>"), "can't read expression"))

#	objects of vegsoup
data(windsfeld)
w <- windsfeld
h <- esyHeader(w, country = "Austria")
stopifnot(identical(h$plot, rownames(w)), all(h$Country == "Austria"))
stopifnot(all(h$DEG_LON > 13 & h$DEG_LON < 14), all(h$DEG_LAT > 47 & h$DEG_LAT < 48))
r <- esy(w, x, header = h, verbose = FALSE)
stopifnot(identical(names(types(r)), rownames(w)))
#	same as with covers of layers put together by hand
s <- species(species(w))
cs <- coverscale(w)
o <- data.frame(plot = s$plot, taxon = taxonomy(taxonomy(w))[s$abbr, "taxon"],
	cover = cs@lims[match(s$cov, cs@codes)])
stopifnot(identical(types(esy(o, x, h, verbose = FALSE)), types(r)))
w$type <- types(r)
stopifnot(identical(as.character(w$type), unname(types(r))))
#	the order of plots is that of the object
i <- rev(seq_len(nrow(w)))[1:20]
stopifnot(identical(types(esy(w[i, ], x, header = h, verbose = FALSE)), types(r)[rownames(w[i, ])]))

#	EUNIS-ESy, a blank is missing in this version
eunis <- read.esy()
stopifnot(length(unique(eunis$types$type)) == 262, any(grepl("GR05", eunis$expressions)))
r <- esy(windsfeld, eunis, verbose = FALSE)
stopifnot(mean(r@taxa$match != "none") > 0.8, sum(types(r) == "?") < 10)

#	polygons
p <- sf::st_as_sfc(sf::st_bbox(c(xmin = 13, ymin = 47, xmax = 14, ymax = 48), crs = 4326))
p <- sf::st_sf(ECO_ID = 7, geometry = p)
h <- esyHeader(w, ecoreg = p, dunes = p["geometry"])
stopifnot(all(h$Ecoreg == 7), all(h$Dunes_Bohn == "Y_DUNES"))

#	missing blank in front of a number
y <- g("<#TC Trees GR 25>", "<#TC Trees GR25>")
stopifnot(identical(types(esy(obs, y, verbose = FALSE)), types(esy(obs, x, verbose = FALSE))))

#	all species with exceptions
y <- g("<#TC Trees GR 25>", "<#T$ EXCEPT #TC Shrubs GR 25>")
stopifnot(identical(unname(types(esy(obs, y, sites, verbose = FALSE))[1:4]), c("T", "T", "Sa", "Sb")))
stopifnot(identical(y$parsed[[1]]$left, list(type = "#T$", except = "Shrubs")))
y <- g("<#TC Trees GR 25>", "<#TC Trees GR #$$ EXCEPT #TC Shrubs>")
stopifnot(unname(types(esy(obs, y, sites, verbose = FALSE))[1:2]) == "T")

#	class VegsoupESY
e <- r <- esy(windsfeld, eunis, esyHeader(windsfeld, country = "Austria"), verbose = FALSE)
stopifnot(is(e, "VegsoupESY"), is(e, "VegsoupPartition"), is(e, "Vegsoup"), validObject(e))
stopifnot(identical(partitionNames(e)[partitioning(e)], unname(types(e))), getK(e) == length(unique(types(e))))
stopifnot(identical(vegsoupESY:::.typeLevels(c("?", "R", "+", "A", "?")), c("A", "R", "+", "?")))
stopifnot(identical(as(e, "Vegsoup"), windsfeld))
stopifnot(identical(matchTaxa(e), e@taxa), identical(classification(e), e@classification))

#	indexing
i <- c(30, 5, 77, 12)
y <- e[i, ]
stopifnot(is(y, "VegsoupESY"), validObject(y), identical(types(y), types(e)[i]))
stopifnot(identical(partitionNames(y)[partitioning(y)], unname(types(y))))
stopifnot(setequal(y@obs$plot, rownames(y)), identical(y@formulas, e@formulas[i, ]))
stopifnot(identical(explain(y, rownames(y)[1], "R"), explain(e, rownames(y)[1], "R")))
y <- partition(e, 1)
stopifnot(is(y, "VegsoupESY"), all(types(y) == partitionNames(e)[1]))
y <- e[, 1:50]
stopifnot(validObject(y), ncol(y) == 50, identical(types(y), types(e)[rownames(y)]))
y <- e[1, ] # a single plot
stopifnot(validObject(y), getK(y) == 1, identical(types(y), types(e)[1]))
stopifnot(identical(types(esy(windsfeld[1, ], eunis, esyHeader(windsfeld[1, ], country = "Austria"), verbose = FALSE)), types(y)))

#	plot names
y <- e
rownames(y) <- paste0("w", rownames(e))
stopifnot(validObject(y), identical(unname(types(y)), unname(types(e))), names(types(y))[1] == rownames(y)[1])
stopifnot(identical(unname(explain(y, rownames(y)[3], "R")), unname(explain(e, rownames(e)[3], "R"))))

#	bind
y <- bind(e[50:20, ], e[60:101, ])
stopifnot(is(y, "VegsoupESY"), validObject(y), nrow(y) == 73, identical(types(y), types(e)[rownames(y)]))
stopifnot(!anyDuplicated(partitionNames(y)))
y <- bind(e[1:10, ], esy(windsfeld[11:20, ], x, verbose = FALSE))
stopifnot(!is(y, "VegsoupESY"), is(y, "VegsoupPartition"))

#	methods of vegsoup
y <- fidelity(e, verbose = FALSE)
z <- fidelity(VegsoupPartition(windsfeld, clustering = factor(types(e), partitionNames(e))), verbose = FALSE)
stopifnot(is(y, "VegsoupPartitionFidelity"), identical(getStat(y), getStat(z)), identical(partitionNames(y), partitionNames(e)))
y <- layers(e, collapse = "0l")
stopifnot(is(y, "VegsoupESY"), validObject(y), length(layers(y)) == 1, identical(types(y), types(e)))
y$foo <- 1
stopifnot(is(y, "VegsoupESY"), all(y$foo == 1))
stopifnot(getK(VegsoupPartition(as(e, "Vegsoup"), k = 3)) == 3)
stopifnot(identical(esy(e, eunis, e@header, verbose = FALSE), e))
invisible(capture.output(show(e)))
