#' Compare two tables
#'
#' Compares `compare` against `base` and describes every difference: columns or
#' rows in one table only, type mismatches, attribute differences and values
#' that differ beyond the tolerance. Columns match by name ignoring the case of
#' the ASCII letters a-z; character values ignore trailing blanks (as in SAS);
#' dates and times compare as SAS values, so a `Date` equals the same SAS date
#' read as a number.
#'
#' @param base The reference table (for example the SAS result).
#' @param compare The table to check (for example the R result).
#' @param keys Column names that identify a row. Without keys, rows match by
#'   position.
#' @param tolerance Numbers are equal when `|a - b| <= threshold`; see `method`.
#' @param method `"mixed"` (threshold `tolerance * max(1, |a|, |b|)`),
#'   `"absolute"` (`tolerance`) or `"relative"` (`tolerance * max(|a|, |b|)`),
#'   spelled exactly.
#' @param attrs Attributes to compare: any of `"label"`, `"format"`,
#'   `"informat"`, `"length"` (haven's `label`, `format.sas`, `informat.sas`,
#'   `width`).
#' @param max_diffs How many differing rows to keep per column.
#' @param names Names for the two tables in the result and report.
#' @return A `parity_result`: a list with the layout of the result JSON.
#'   Printing it shows [parity_report()].
#' @export
#' @examples
#' sas <- data.frame(USUBJID = c("01", "02"), AGE = c(64, 23))
#' r <- data.frame(USUBJID = c("02", "01"), AGE = c(23, 64.5))
#' parity_compare(sas, r, keys = "USUBJID")
parity_compare <- function(base, compare, keys = NULL, tolerance = 1.5e-8,
                           method = c("mixed", "absolute", "relative"),
                           attrs = character(0), max_diffs = 10L,
                           names = c("base", "compare")) {
  # exact names only, as in Python (match.arg() would accept a prefix such as "abs")
  if (identical(method, .par_methods)) method <- .par_methods[1]
  if (!is.character(method) || length(method) != 1 || is.na(method) || !method %in% .par_methods) {
    .par_error("method must be one of ", paste(.par_methods, collapse = ", "))
  }
  keys <- as.character(keys)
  attrs <- as.character(attrs)
  bad <- setdiff(attrs, .par_attrs)
  if (length(bad)) {
    .par_error("attrs must be drawn from ", paste(.par_attrs, collapse = ", "),
               "; got ", paste(bad, collapse = ", "))
  }
  if (!is.numeric(tolerance) || length(tolerance) != 1 || is.na(tolerance) || tolerance < 0) {
    .par_error("tolerance must be a number >= 0")
  }
  if (!is.numeric(max_diffs) || length(max_diffs) != 1 || is.na(max_diffs) || max_diffs < 0) {
    .par_error("max_diffs must be >= 0")
  }
  max_diffs <- as.integer(max_diffs)
  tolerance <- as.double(tolerance)
  base <- as.data.frame(base, stringsAsFactors = FALSE, optional = TRUE)
  compare <- as.data.frame(compare, stringsAsFactors = FALSE, optional = TRUE)
  bname <- names[1]
  cname <- names[2]

  bmap <- .par_name_map(base, bname)
  cmap <- .par_name_map(compare, cname)
  common <- unname(bmap[names(bmap) %in% names(cmap)])
  only_base <- unname(bmap[!names(bmap) %in% names(cmap)])
  only_compare <- unname(cmap[!names(cmap) %in% names(bmap)])
  kinds <- list()
  type_mismatch <- list()
  for (b in common) {
    c <- cmap[[.par_upper(b)]]
    kb <- .par_col_kind(base[[b]], b)
    kc <- .par_col_kind(compare[[c]], c)
    # a column with no non-missing value takes the other table's kind, else num
    if (is.null(kb)) kb <- if (is.null(kc)) "num" else kc
    if (is.null(kc)) kc <- kb
    if (kb == kc) kinds[[b]] <- kb
    else type_mismatch[[length(type_mismatch) + 1]] <- list(name = b, base = kb, compare = kc)
  }

  key_cols <- character(0)
  for (k in keys) {
    b <- bmap[.par_upper(k)]
    if (is.na(b) || !.par_upper(k) %in% names(cmap)) .par_error("key '", k, "' is not a column of both tables")
    if (is.null(kinds[[b]])) .par_error("key '", k, "' has different types in the two tables")
    key_cols <- c(key_cols, unname(b))
  }
  key_cols <- unique(key_cols)  # a key named twice (in any case) counts once

  nb <- nrow(base)
  nc <- nrow(compare)
  bvals <- lapply(stats::setNames(names(kinds), names(kinds)), function(b) .par_values(base[[b]], kinds[[b]]))
  cvals <- lapply(stats::setNames(names(kinds), names(kinds)),
                  function(b) .par_values(compare[[cmap[[.par_upper(b)]]]], kinds[[b]]))

  key_obj <- function(vals, i) {
    if (!length(key_cols)) return(NULL)
    stats::setNames(lapply(key_cols, function(b) .par_scalar(vals[[b]][i], kinds[[b]])), key_cols)
  }

  if (length(key_cols)) {
    bk <- .par_key_strings(bvals, key_cols, kinds)
    ck <- .par_key_strings(cvals, key_cols, kinds)
    for (side in list(list(bk, bvals, bname), list(ck, cvals, cname))) {
      d <- which(duplicated(side[[1]]))
      if (length(d)) {
        i <- d[1]
        shown <- paste(vapply(key_cols, function(b) {
          paste0(b, "=", .par_json_scalar(.par_scalar(side[[2]][[b]][i], kinds[[b]])))
        }, character(1)), collapse = ", ")
        .par_error(side[[3]], ": duplicate key ", shown)
      }
    }
    m <- match(bk, ck)
    bi <- which(!is.na(m))
    ci <- m[bi]
    rows_ob <- which(is.na(m))
    rows_oc <- which(!ck %in% bk)
  } else {
    n <- min(nb, nc)
    bi <- ci <- seq_len(n)
    rows_ob <- if (nb > n) (n + 1):nb else integer(0)
    rows_oc <- if (nc > n) (n + 1):nc else integer(0)
  }

  attr_diffs <- list()
  for (b in common) {
    c <- cmap[[.par_upper(b)]]
    for (a in attrs) {
      va <- .par_attr(base[[b]], a)
      vb <- .par_attr(compare[[c]], a)
      if (!identical(va, vb)) {
        attr_diffs[[length(attr_diffs) + 1]] <- list(name = b, attr = a, base = va, compare = vb)
      }
    }
  }

  values <- list()
  for (b in names(kinds)) {
    if (b %in% key_cols) next
    kind <- kinds[[b]]
    x <- bvals[[b]][bi]
    y <- cvals[[b]][ci]
    if (kind == "char") {
      diff <- x != y
      maxd <- NULL
    } else {
      xm <- is.na(x)
      ym <- is.na(y)
      d <- abs(x - y)
      thr <- switch(method,
        absolute = rep(tolerance, length(x)),
        relative = tolerance * pmax(abs(x), abs(y)),
        mixed = tolerance * pmax(1, abs(x), abs(y))
      )
      fin <- is.finite(x) & is.finite(y)
      same <- (xm & ym) | (!xm & !ym & ((x == y) | (fin & d <= thr)))
      same[is.na(same)] <- FALSE
      diff <- !same
      both <- diff & !xm & !ym
      maxd <- if (any(both)) max(d[both]) else NULL
    }
    n <- sum(diff)
    if (n == 0) next
    where <- utils::head(which(diff), max_diffs)
    diffs <- lapply(where, function(w) {
      list(row = as.integer(bi[w]), keys = key_obj(bvals, bi[w]),
           base = .par_scalar(x[w], kind), compare = .par_scalar(y[w], kind))
    })
    values[[length(values) + 1]] <- list(name = b, n_diff = as.integer(n), max_abs_diff = maxd,
                                         diffs = diffs)
  }

  equal <- !(length(only_base) || length(only_compare) || length(type_mismatch) ||
             length(rows_ob) || length(rows_oc) || length(attr_diffs) || length(values))
  res <- list(
    parity = 1L,
    equal = equal,
    base = list(name = bname, rows = as.integer(nb), columns = as.integer(ncol(base))),
    compare = list(name = cname, rows = as.integer(nc), columns = as.integer(ncol(compare))),
    options = list(keys = as.list(key_cols), tolerance = tolerance, method = method,
                   attrs = as.list(attrs), max_diffs = max_diffs),
    columns = list(only_base = as.list(only_base), only_compare = as.list(only_compare),
                   type_mismatch = type_mismatch),
    rows = list(
      n_only_base = length(rows_ob),
      only_base = lapply(utils::head(rows_ob, max_diffs),
                         function(i) list(row = as.integer(i), keys = key_obj(bvals, i))),
      n_only_compare = length(rows_oc),
      only_compare = lapply(utils::head(rows_oc, max_diffs),
                            function(j) list(row = as.integer(j), keys = key_obj(cvals, j)))
    ),
    attrs = attr_diffs,
    values = values
  )
  structure(res, class = "parity_result")
}

#' Expect two tables to match
#'
#' A testthat expectation: compares `object` with `expected` using
#' [parity_compare()] and fails with the [parity_report()] when they differ.
#'
#' @param object The table to check (for example the R result).
#' @param expected The reference table (for example the SAS result).
#' @param ... Options passed to [parity_compare()]. `names` defaults to
#'   `c("expected", "actual")`.
#' @return The `parity_result`, invisibly.
#' @export
expect_parity <- function(object, expected, ...) {
  args <- list(...)
  if (is.null(args$names)) args$names <- c("expected", "actual")
  res <- do.call(parity_compare, c(list(expected, object), args))
  testthat::expect(isTRUE(res$equal), paste0("\n", .par_report_text(res)))
  invisible(res)
}

#' Text report of a comparison
#'
#' @param result A `parity_result`, or the path of a result JSON file written
#'   by [parity_write()] in R or Python, or by `%expect_parity` in SAS.
#' @return The report as one string (lines end in a newline).
#' @export
parity_report <- function(result) {
  if (is.character(result)) result <- parity_read(result)
  .par_report_text(result)
}

#' @export
print.parity_result <- function(x, ...) {
  cat(.par_report_text(x))
  invisible(x)
}

#' Write a comparison result as JSON
#'
#' Writes the result in the layout of `spec/SPEC.md`, the same bytes Python
#' writes for the same comparison.
#'
#' @param result A `parity_result`.
#' @param path File to write.
#' @return `path`, invisibly.
#' @export
parity_write <- function(result, path) {
  .par_write_utf8(.par_result_json(result), path)
  invisible(path)
}

#' Read a comparison result
#'
#' @param path A result JSON file written by any implementation.
#' @return A `parity_result`.
#' @export
parity_read <- function(path) {
  # read the bytes ourselves: a UTF-8 byte-order mark is skipped silently, as in
  # Python (jsonlite warns "illegal UTF8 byte-order-mark")
  bytes <- readBin(path, "raw", file.info(path)$size)
  if (length(bytes) >= 3 && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) bytes <- bytes[-(1:3)]
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  res <- jsonlite::parse_json(text, simplifyVector = FALSE)
  if (!identical(as.integer(res$parity), 1L)) .par_error("not a parity result (version 1)")
  structure(res, class = "parity_result")
}
