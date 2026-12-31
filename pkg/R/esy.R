#	classification of plots

#	number of plots without data for the fields of the expert system
.missing <- function (header, expert) {
	vapply(names(expert$header), function (i) {
		h <- .column(header, i)
		if (is.null(h)) nrow(header) else sum(is.na(h) | h == "")
	}, 1L)
}

esy <- function (x, expert, ...) UseMethod("esy")

esy.default <- function (x, expert, header = NULL, synonyms = NULL, verbose = TRUE, ...) {
	if (!inherits(expert, "esy")) stop("expert must be a value of read.esy()")
	x <- as.data.frame(x)
	if (!all(c("plot", "taxon", "cover") %in% names(x))) stop("x needs columns plot, taxon and cover")
	if (nrow(x) == 0) stop("there are no species")
	obs <- data.frame(plot = as.character(x$plot), taxon = as.character(x$taxon), cover = as.numeric(x$cover))
	if (anyNA(obs$cover) || any(obs$cover < 0 | obs$cover > 100))
		stop("cover must be percentages without missing values")
	obs <- obs[obs$cover > 0, ]
	
	if (is.null(header)) header <- data.frame(plot = unique(as.character(x$plot)))
	header <- as.data.frame(header)
	if (is.null(header$plot)) stop("header needs a column plot")
	header$plot <- as.character(header$plot)
	if (anyDuplicated(header$plot)) stop("plots of header are not unique")
	if (!all(obs$plot %in% header$plot)) stop("some plots are missing in header")
	
	taxa <- matchTaxa(obs$taxon, expert, synonyms)
	#	unknown taxa are needed for total cover
	new <- ifelse(is.na(taxa$esy), taxa$taxon, taxa$esy)
	obs$original <- obs$taxon
	obs$taxon <- new[match(obs$original, taxa$taxon)]
	
	r <- .classify(obs, header, expert, header$plot)
	
	m <- .missing(header, expert)
	r <- c(r, list(taxa = taxa, obs = obs, header = header, expert = expert, missing = m))
	class(r) <- "esyClassification"
	
	if (verbose) {
		k <- taxa$match == "none"
		if (any(k)) message(sum(k), " of ", nrow(taxa), " taxa are not in the expert system, see matchTaxa(x)")
		if (any(m > 0)) {
			message("missing sites data (number of plots), types that need it may not be found: ",
				paste0(names(m)[m > 0], " (", m[m > 0], ")", collapse = ", "))
		}
	}
	return(r)
}

#	covers in percent
.percent <- function (x) {
	s <- species(species(x))
	cs <- coverscale(x)
	if (is.null(cs@codes)) {
		r <- suppressWarnings(as.numeric(s$cov))
	}
	else {
		r <- cs@lims[match(as.character(s$cov), cs@codes)]
	}
	if (anyNA(r)) stop("can't translate covers to percentages, check coverscale(x)", call. = FALSE)
	#	presence and absence, or counts
	if (max(r) <= 1 && length(unique(r)) == 1)
		stop("x has no covers but only presences", call. = FALSE)
	if (max(r) > 100) stop("covers exceed 100 percent", call. = FALSE)
	return(data.frame(plot = as.character(s$plot), abbr = s$abbr, cover = r))
}

esy.Vegsoup <- function (x, expert, header = esyHeader(x), synonyms = NULL, verbose = TRUE, ...) {
	x <- as(x, "Vegsoup") # also if x is already classified
	s <- .percent(x)
	t <- taxonomy(taxonomy(x))
	obs <- data.frame(plot = s$plot, taxon = as.character(t$taxon)[match(s$abbr, t$abbr)], cover = s$cover)
	header <- as.data.frame(header)
	if (is.null(header$plot)) {
		if (nrow(header) != nrow(x)) stop("header needs a column plot")
		header$plot <- rownames(x)
	}
	i <- match(rownames(x), header$plot)
	if (anyNA(i)) stop("some plots are missing in header")
	header <- header[i, , drop = FALSE]
	return(.VegsoupESY(x, esy.default(obs, expert, header, synonyms, verbose, ...)))
}

#	vector of types in the order of plots
types <- function (x) {
	x <- classification(x)
	setNames(x$type, x$plot)
}

as.data.frame.esyClassification <- function (x, ...) x$classification

print.esyClassification <- function (x, ...) {
	k <- x$classification
	n <- sort(table(k$type), decreasing = TRUE)
	label <- k$label[match(names(n), k$type)]
	label[names(n) == "?"] <- "not assigned"
	label[names(n) == "+"] <- "several types of the same priority"
	cat("expert system:", x$expert$file, "\nplots        :", nrow(k),
		"\ntaxa         :", nrow(x$taxa), "of which", sum(x$taxa$match != "none"), "are in the expert system\n\n")
	print(data.frame(type = names(n), plots = as.vector(n), label = label), row.names = FALSE, right = FALSE)
	invisible(x)
}
