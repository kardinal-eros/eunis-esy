#	match taxon names with the names of the expert system

#	named vector, names of an expert system are translated to the names used in groups
.dictionary <- function (expert) {
	a <- expert$aggregates
	member <- unlist(a, use.names = FALSE)
	to <- rep(names(a), lengths(a))
	#	names of groups and formulas stay as they are, unless they are aggregated
	s <- lapply(expert$parsed, function (x) {
		if (x$type != "species") return(NULL)
		c(x$left$name, x$left$except, x$right$name, x$right$except)
	})
	own <- unique(c(names(a), unlist(expert$groups, use.names = FALSE), setdiff(unlist(s), names(expert$groups))))
	#	a name listed below another name belongs to it, the first one counts
	i <- !duplicated(member) & !member %in% names(a)
	r <- setNames(to[i], member[i])
	own <- setdiff(own, names(r))
	return(c(r, setNames(own, own)))
}

#	Different ways to write a name, most similar first. Items are lists with the
#	names to look for and the kind of the match.
.variants <- function (x) {
	x <- .trim(gsub("[[:space:]]+", " ", gsub("[\"\u201c\u201d]", "", x)))
	x <- gsub("\\b(ssp|subsp)\\.? ", "subsp. ", x)
	x <- gsub("\u00d7 ?", "x ", x)
	strict <- sub(" (s\\. ?str|s\\. ?lat|s\\. ?l|sensu lato|sensu stricto)\\.?$", "", x)
	wide <- sub(" (aggr?|s\\. ?lat|s\\. ?l)\\.?$", "", x)
	w <- strsplit(strict, " ", fixed = TRUE)[[1]]
	r <- list(spelling = c(strict, x))
	if (wide != x) r <- c(list(spelling = x), list(aggregate = c(paste(wide, c("aggr.", "agg.", "s.l.")), wide)))
	#	hybrids and undetermined plants don't belong to a species
	if (length(w) > 1 && !"x" %in% w && !w[2] %in% c("sp.", "spec.", "species", "Sect.", "sect.")) {
		b <- paste(w[1:2], collapse = " ")
		if (length(w) == 4 && w[2] == w[4]) r <- c(r, list(species = b))
		if (length(w) > 2 && wide == x) r <- c(r, list(species = b))
		#	only the aggregate of the species is known
		if (wide == x) r <- c(r, list(aggregate = paste(b, c("aggr.", "agg.", "s.l."))))
	}
	return(r)
}

matchTaxa <- function (x, expert, synonyms = NULL) {
	#	names were already matched by esy()
	if (missing(expert) && (inherits(x, "VegsoupESY") || inherits(x, "esyClassification")))
		return(.asClassification(x)$taxa)
	if (inherits(x, "Vegsoup")) x <- taxonomy(x)$taxon
	if (!inherits(expert, "esy")) stop("expert must be a value of read.esy()")
	x <- unique(as.character(x))
	d <- .dictionary(expert)
	
	r <- data.frame(taxon = x, esy = unname(d[x]), match = ifelse(x %in% names(d), "exact", NA))
	
	#	supplied by the user, has priority
	if (!is.null(synonyms)) {
		if (is.character(synonyms) && length(synonyms) == 1 && file.exists(synonyms))
			synonyms <- read.csv(synonyms, encoding = "UTF-8")
		synonyms <- as.data.frame(synonyms)
		if (!all(c("taxon", "esy") %in% names(synonyms)))
			stop("synonyms need columns taxon and esy")
		synonyms <- synonyms[!is.na(synonyms$esy) & synonyms$esy != "", ]
		bad <- setdiff(synonyms$esy, names(d))
		if (length(bad) > 0)
			warning("not in the expert system: ", paste(bad, collapse = ", "), call. = FALSE)
		synonyms <- synonyms[synonyms$esy %in% names(d), ]
		i <- match(x, synonyms$taxon)
		#	also without s. str. and the like
		j <- which(is.na(i) & is.na(r$esy))
		i[j] <- match(vapply(x[j], function (x) .variants(x)[[1]][1], ""), synonyms$taxon)
		r$esy[!is.na(i)] <- unname(d[synonyms$esy[i[!is.na(i)]]])
		r$match[!is.na(i)] <- "synonym"
	}
	for (i in which(is.na(r$esy))) {
		v <- .variants(x[i])
		for (j in seq_along(v)) {
			k <- v[[j]][v[[j]] %in% names(d)]
			if (length(k) > 0) {
				r$esy[i] <- d[[k[1]]]
				r$match[i] <- names(v)[j]
				break
			}
		}
	}
	r$match[is.na(r$match)] <- "none"
	r$match <- factor(r$match, levels = c("exact", "synonym", "spelling", "aggregate", "species", "none"))
	return(r)
}
