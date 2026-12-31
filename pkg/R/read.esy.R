#	read expert system files of JUICE and TURBOVEG 3

.trim <- function (x) gsub("^[[:space:]]+|[[:space:]]+$", "", x)

#	lines of a section, without empty lines and comments
.section <- function (x, i, file) {
	a <- grep(paste0("^SECTION ", i), x)
	if (length(a) != 2) stop("need start and end of section ", i, " in file ", file, call. = FALSE)
	x <- x[seq_len(a[2] - a[1] - 1) + a[1]]
	x[!grepl("---", x, fixed = TRUE) & grepl("[^[:space:]]", x)]
}

#	list of indented lines, named by the lines that are not indented
.blocks <- function (x) {
	i <- !grepl("^[[:space:]]", x)
	if (length(x) == 0) return(list())
	if (!i[1]) stop("section starts with an indented line", call. = FALSE)
	#	the rest of the line is the number of the group
	x <- .trim(sub("[[:space:]]+(-[[:space:]]+)?[0-9]+[[:space:]]*$", "", x))
	g <- factor(cumsum(i), levels = seq_len(sum(i)))
	r <- unname(split(x[!i], g[!i]))
	return(setNames(lapply(r, unique), x[i]))
}

#	split a formula into tokens, translate it to R and collect its expressions
.formula <- function (x, name) {
	k <- gregexpr("<[^<>]*>|[][(){}]|\\b(AND|OR|NOT)\\b", x)
	if (grepl("[^[:space:]]", paste(regmatches(x, k, invert = TRUE)[[1]], collapse = "")))
		stop("can't read formula of type ", name, ":\n", x, call. = FALSE)
	k <- regmatches(x, k)[[1]]
	e <- startsWith(k, "<")
	expr <- .trim(gsub("[[:space:]]+", " ", substr(k[e], 2, nchar(k[e]) - 1)))
	k[k %in% c("[", "{")] <- "("
	k[k %in% c("]", "}")] <- ")"
	#	NOT means AND NOT, unless there is nothing in front of it
	before <- c("(", k[-length(k)])
	not <- k == "NOT"
	k[not] <- ifelse(before[not] %in% c("(", "AND", "OR"), "!", "& !")
	k[k == "AND"] <- "&"
	k[k == "OR"] <- "|"
	return(list(token = k, expressions = expr))
}

#	names of groups or species and the type of the value
.names <- function (x) {
	x <- .trim(strsplit(x, "|", fixed = TRUE)[[1]])
	p <- grepl("^(###|##[DNCQ]|#TC|#SC|#[0-9]{2}) ", x)
	list(type = ifelse(p, substr(x, 1, 3), "species"), name = ifelse(p, .trim(substring(x, 4)), x))
}

#	one side of an expression: value type, names of groups or species, exceptions
.side <- function (x) {
	x <- .trim(x)
	if (grepl("^-?[0-9]+(\\.[0-9]+)?$", x)) return(list(type = "number", value = as.numeric(x)))
	if (grepl("^\\$[0-9]+$", x)) return(list(type = "percent", value = as.numeric(substring(x, 2))))
	#	all species of a plot, or all others
	if (grepl("^#[T$]\\$( |$)", x)) {
		r <- list(type = substr(x, 1, 3))
		y <- .trim(sub("^EXCEPT ", "", .trim(substring(x, 4))))
		if (y != "") r$except <- .names(y)$name
		return(r)
	}
	
	x <- strsplit(x, " EXCEPT ", fixed = TRUE)[[1]]
	if (length(x) > 2) stop("more than one EXCEPT", call. = FALSE)
	a <- .names(x[1])
	if (length(unique(a$type)) != 1) stop("different types of groups are combined", call. = FALSE)
	r <- list(type = a$type[1], name = a$name)
	if (length(x) == 2) r$except <- .names(x[2])$name
	return(r)
}

#	expression as list of left side, operator and right side
.expression <- function (x) {
	#	missing blank in front of a number, as in version 2025-10-03 of EUNIS-ESy
	x <- sub(" (GR|GE|EQ)([$]?[0-9.]+)$", " \\1 \\2", x)
	m <- regexpr(" (GR|GE|EQ) ", x)
	left <- if (m > 0) substr(x, 1, m - 1) else x
	op <- if (m > 0) substr(x, m + 1, m + 2) else NA_character_
	right <- if (m > 0) .trim(substring(x, m + 4)) else NA_character_
	
	#	data of sites
	if (grepl("^\\$\\$[CN] ", left)) {
		num <- startsWith(left, "$$N")
		if (is.na(op) || (!num && op != "EQ")) stop("can't read expression <", x, ">", call. = FALSE)
		value <- if (num) suppressWarnings(as.numeric(right)) else right
		if (is.na(value)) stop("can't read expression <", x, ">", call. = FALSE)
		return(list(type = "header", field = .trim(substring(left, 4)), numeric = num, op = op, value = value))
	}
	r <- list(type = "species", left = .side(left), op = op)
	if (!is.na(op)) r$right <- .side(right)
	else if (!grepl("^#[#0-9]", r$left$type)) stop("can't read expression <", x, ">", call. = FALSE)
	return(r)
}

read.esy <- function (file, code = TRUE, encoding = "UTF-8") {
	if (missing(file)) file <- system.file("extdata/EUNIS-ESy-2025-10-03.txt.gz", package = "vegsoupESY")
	if (!file.exists(file)) stop("there is no file ", file)
	x <- readLines(file, warn = FALSE, encoding = encoding)
	x <- sub("\r$", "", sub("^\ufeff", "", x))
	
	aggregates <- .blocks(.section(x, 1, file))
	groups <- .blocks(.section(x, 2, file))
	
	#	header data can be listed among the groups
	p <- substr(names(groups), 1, 3)
	groups <- groups[p %in% c("###", "##D")]
	p <- substr(names(groups), 1, 3)
	names(groups) <- .trim(substring(names(groups), 4))
	if (anyDuplicated(names(groups))) {
		stop("duplicated groups: ", paste(names(groups)[duplicated(names(groups))], collapse = ", "))
	}
	#	groups with a common number are compared to each other
	set <- ifelse(p == "##D", sub("^(\\+[0-9]+) .*$", "\\1", names(groups)), NA)
	
	s <- .section(x, 3, file)
	#	names of types start with their priority, formulas may have several lines
	i <- grepl("^[0-9A-Za-z][[:space:]]{2,}[^[:space:]]", s)
	if (!any(i) || !i[1]) stop("can't find types in section 3")
	g <- cumsum(i)
	name <- .trim(substring(s[i], 2))
	formula <- vapply(seq_len(sum(i)), function (j) paste(s[g == j & !i], collapse = " "), "")
	priority <- match(substr(s[i], 1, 1), c(0:9, LETTERS, letters))
	if (any(formula == "")) {
		warning("types without formula are dropped: ", paste(name[formula == ""], collapse = ", "))
		name <- name[formula != ""]
		priority <- priority[formula != ""]
		formula <- formula[formula != ""]
	}
	
	#	exclamation marks distinguish several formulas of the same type
	abbr <- if (code) sub("^([^[:space:]!]+).*$", "\\1", name) else name
	label <- if (code) .trim(sub("^[^[:space:]!]+!*", "", name)) else name
	label <- sub(" [0-9]{1,2}$", "", label) # running number of formulas
	
	f <- Map(.formula, formula, name)
	expr <- unique(unlist(lapply(f, "[[", "expressions"), use.names = FALSE))
	calls <- lapply(seq_along(f), function (j) {
		k <- f[[j]]$token
		k[startsWith(k, "<")] <- sprintf("E[[%d]]", match(f[[j]]$expressions, expr))
		tryCatch(parse(text = paste(k, collapse = " "), keep.source = FALSE)[[1]],
			error = function (e) stop("can't read formula of type ", name[j], ":\n", formula[j], call. = FALSE))
	})
	uses <- lapply(f, function (x) match(unique(x$expressions), expr))
	parsed <- lapply(expr, function (x) tryCatch(.expression(x),
		error = function (e) stop(conditionMessage(e), " in <", x, ">", call. = FALSE)))
	
	#	fields of sites data and their values in formulas
	h <- parsed[vapply(parsed, "[[", "", "type") == "header"]
	field <- vapply(h, "[[", "", "field")
	header <- lapply(split(h, field), function (x) sort(unique(unlist(lapply(x, "[[", "value")))))
	
	r <- list(file = sub("\\.gz$", "", basename(file)),
		aggregates = aggregates, groups = groups, set = set,
		types = data.frame(type = abbr, label = label, priority = priority, formula = formula),
		expressions = expr, parsed = parsed, calls = calls, uses = unname(uses), header = header)
	
	#	comparisons need the set of a group
	for (i in seq_along(parsed)) {
		e <- parsed[[i]]
		if (e$type == "species" && is.na(e$op) && grepl("^##[DNCQ]", e$left$type) &&
			(!all(e$left$name %in% names(groups)) || anyNA(set[match(e$left$name, names(groups))])))
			stop("group of <", expr[i], "> is not in section 2")
	}
	class(r) <- "esy"
	return(r)
}

print.esy <- function (x, ...) {
	cat("expert system    :", x$file,
		"\ntypes            :", length(unique(x$types$type)), "with", nrow(x$types), "formulas",
		"\nspecies groups   :", length(x$groups),
		"\naggregated taxa  :", length(x$aggregates),
		"\nsites data       :", paste(names(x$header), collapse = ", "), "\n")
	invisible(x)
}
