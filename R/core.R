# Internal helpers. The rules are in spec/SPEC.md; python/src/tandemparity/_core.py
# is the reference implementation and this file follows it step for step.

.par_methods <- c("mixed", "absolute", "relative")
.par_attrs <- c("label", "format", "informat", "length")
.par_attr_names <- c(label = "label", format = "format.sas", informat = "informat.sas",
                     length = "width")
.par_epoch_days <- 3653
.par_epoch_secs <- 315619200

.par_error <- function(...) stop(paste0(...), call. = FALSE)

.par_obj <- function(...) {
  x <- list(...)
  if (length(x) == 0) names(x) <- character(0)
  x
}

.par_kind <- function(col, name) {
  if (is.factor(col) || is.character(col)) return("char")
  if (inherits(col, c("Date", "POSIXt", "difftime"))) return("num")
  if ((is.numeric(col) || is.logical(col)) && !is.complex(col)) return("num")
  .par_error("column '", name, "': unsupported type ", class(col)[1])
}

# SAS datetime values (spec section 1): wall-clock whole seconds since 1960 plus
# the fraction rounded to microseconds, added in double precision. Python does
# the same from integer datetime64 values, so both write the same doubles.
.par_datetime_values <- function(col) {
  col <- as.POSIXct(col)
  secs <- unclass(col)
  attributes(secs) <- NULL
  ok <- is.finite(secs)
  whole <- floor(secs[ok])
  us <- round((secs[ok] - whole) * 1e6)
  carry <- us >= 1e6
  whole[carry] <- whole[carry] + 1
  us[carry] <- 0
  tz <- attr(col, "tzone", exact = TRUE)
  if (is.null(tz) || !tz[1] %in% c("UTC", "GMT", "Etc/UTC")) {
    wall <- as.POSIXct(format(.POSIXct(whole, tz = if (is.null(tz)) "" else tz[1]),
                              "%Y-%m-%d %H:%M:%S"), tz = "UTC")
    whole <- as.numeric(wall)
  }
  secs[ok] <- (whole + .par_epoch_secs) + us / 1e6
  secs
}

# The column's kind, or NULL when it has no non-missing value (no rows, or all
# missing): such a column has no kind of its own (spec section 1).
.par_col_kind <- function(col, name) {
  kind <- .par_kind(col, name)  # unsupported types are an error even when all missing
  if (all(is.na(col))) NULL else kind
}

.par_num_values <- function(col) {
  if (inherits(col, "Date")) {
    v <- unclass(col)
    attributes(v) <- NULL
    return(as.numeric(v) + .par_epoch_days)
  }
  if (inherits(col, "POSIXt")) return(.par_datetime_values(col))
  if (inherits(col, "difftime")) return(as.numeric(col, units = "secs"))
  v <- as.numeric(col)
  attributes(v) <- NULL
  v
}

.par_char_values <- function(col) {
  x <- enc2utf8(as.character(col))
  x[is.na(x)] <- ""
  sub(" +$", "", x)
}

.par_values <- function(col, kind) {
  if (all(is.na(col))) return(if (kind == "char") rep("", length(col)) else rep(NA_real_, length(col)))
  if (kind == "char") .par_char_values(col) else .par_num_values(col)
}

.par_scalar <- function(v, kind) {
  if (kind == "char") return(v)
  if (is.na(v)) NULL else as.double(v)
}

.par_attr <- function(col, attr) {
  v <- attr(col, .par_attr_names[[attr]], exact = TRUE)
  if (is.null(v) || length(v) == 0 || is.na(v[1])) return(NULL)
  if (attr == "length") return(as.character(as.integer(v[1])))
  enc2utf8(as.character(v[1]))
}

# Upper-case the ASCII letters a-z only (spec section 2): toupper() depends on
# the locale and Python's str.upper() maps "ß" to "SS".
.par_upper <- function(x) {
  chartr("abcdefghijklmnopqrstuvwxyz", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", enc2utf8(as.character(x)))
}

.par_name_map <- function(df, label) {
  nms <- names(df)
  up <- .par_upper(nms)
  d <- which(duplicated(up))
  if (length(d)) {
    first <- nms[match(up[d[1]], up)]
    .par_error(label, ": column names '", first, "' and '", nms[d[1]], "' clash (case is ignored)")
  }
  stats::setNames(nms, up)
}

# A string that identifies a row's key values exactly (sprintf %a is exact).
.par_key_strings <- function(vals, key_cols, kinds) {
  parts <- lapply(key_cols, function(b) {
    v <- vals[[b]]
    # paste0() recycles zero-length arguments to "c:", which would invent a row
    if (!length(v)) return(character(0))
    if (kinds[[b]] == "char") return(paste0("c", nchar(v, type = "bytes"), ":", v))
    out <- rep("nNA", length(v))
    ok <- !is.na(v)
    w <- v[ok]
    w[w == 0] <- 0
    out[ok] <- paste0("n", sprintf("%a", w))
    out
  })
  if (length(parts) == 0) return(character(0))
  do.call(paste, c(parts, sep = "\037"))
}

# ------------------------------------------------------------------- JSON

# C printf "%.<p>g", correctly rounded: base R's sprintf() on Windows misrounds
# the 16th and 17th digits for some values; jsonlite uses the C runtime's printf.
.par_g <- function(v, p) {
  if (length(v) == 0) return(character(0))
  s <- as.character(jsonlite::toJSON(v, digits = I(p)))
  strsplit(substr(s, 2, nchar(s) - 1), ",", fixed = TRUE)[[1]]
}

# Text to double, correctly rounded (base R's as.numeric() is not always).
.par_parse_num <- function(s) {
  as.double(jsonlite::parse_json(paste0("[", paste(s, collapse = ","), "]"),
                                 simplifyVector = TRUE))
}

.par_fmt_num <- function(x) {
  if (is.infinite(x)) return(if (x > 0) "\"Infinity\"" else "\"-Infinity\"")
  if (x == 0) return("0")
  for (p in c(15, 16, 17)) {
    s <- .par_g(x, p)
    if (.par_parse_num(s) == x) return(s)
  }
  s
}

.par_json_str <- function(v) {
  s <- enc2utf8(as.character(v))
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub("\"", "\\\"", s, fixed = TRUE)
  s <- gsub("\n", "\\n", s, fixed = TRUE)
  s <- gsub("\r", "\\r", s, fixed = TRUE)
  s <- gsub("\t", "\\t", s, fixed = TRUE)
  cp <- utf8ToInt(s)
  if (length(cp) && any(cp < 32L)) {
    s <- paste0(vapply(cp, function(c) if (c < 32L) sprintf("\\u%04x", c) else intToUtf8(c),
                       character(1)), collapse = "")
  }
  paste0("\"", s, "\"")
}

.par_json_scalar <- function(v) {
  if (is.null(v) || (length(v) == 1 && is.na(v) && !is.character(v))) return("null")
  if (is.logical(v)) return(if (v) "true" else "false")
  if (is.integer(v)) return(as.character(v))
  if (is.numeric(v)) return(.par_fmt_num(v))
  .par_json_str(v)
}

.par_dump <- function(v, depth = 0L) {
  pad <- strrep("  ", depth + 1L)
  end <- strrep("  ", depth)
  if (is.list(v)) {
    if (length(v) == 0) return(if (is.null(names(v))) "[]" else "{}")
    if (!is.null(names(v))) {
      body <- vapply(seq_along(v), function(i) {
        paste0(pad, .par_json_str(names(v)[i]), ": ", .par_dump(v[[i]], depth + 1L))
      }, character(1))
      return(paste0("{\n", paste(body, collapse = ",\n"), "\n", end, "}"))
    }
    body <- vapply(v, function(x) paste0(pad, .par_dump(x, depth + 1L)), character(1))
    return(paste0("[\n", paste(body, collapse = ",\n"), "\n", end, "]"))
  }
  .par_json_scalar(v)
}

.par_result_json <- function(result) paste0(.par_dump(unclass(result)), "\n")

.par_write_utf8 <- function(text, path) {
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(text)), con)
}

# ------------------------------------------------------------------- report

# A count as plain digits: paste() would print a double such as 1e5 as "1e+05".
.par_count <- function(n) sprintf("%.0f", as.numeric(n))

.par_plural <- function(n, word) {
  if (n == 1) paste(.par_count(n), word) else paste0(.par_count(n), " ", word, "s")
}

.par_row_label <- function(entry) {
  k <- entry$keys
  if (length(k)) {
    return(paste(vapply(names(k), function(n) paste0(n, "=", .par_json_scalar(k[[n]])),
                        character(1)), collapse = ", "))
  }
  paste("row", .par_count(entry$row))
}

.par_report_text <- function(r) {
  bn <- r$base$name
  cn <- r$compare$name
  lines <- paste0("parity: ", if (isTRUE(r$equal)) "EQUAL" else "NOT EQUAL", " (", bn, " vs ", cn, ")")
  second <- paste0("rows: ", .par_count(r$base$rows), " vs ", .par_count(r$compare$rows),
                   "; columns: ", .par_count(r$base$columns), " vs ", .par_count(r$compare$columns))
  keys <- unlist(r$options$keys)
  if (length(keys)) second <- paste0(second, "; keys: ", paste(keys, collapse = ", "))
  lines <- c(lines, second)
  if (!isTRUE(r$equal)) {
    cols <- r$columns
    if (length(cols$only_base)) {
      lines <- c(lines, paste0("columns only in ", bn, ": ", paste(unlist(cols$only_base), collapse = ", ")))
    }
    if (length(cols$only_compare)) {
      lines <- c(lines, paste0("columns only in ", cn, ": ", paste(unlist(cols$only_compare), collapse = ", ")))
    }
    if (length(cols$type_mismatch)) {
      tm <- vapply(cols$type_mismatch, function(t) paste0(t$name, " (", t$base, " vs ", t$compare, ")"),
                   character(1))
      lines <- c(lines, paste0("type mismatches: ", paste(tm, collapse = ", ")))
    }
    for (side in c("base", "compare")) {
      n <- r$rows[[paste0("n_only_", side)]]
      if (n > 0) {
        shown <- r$rows[[paste0("only_", side)]]
        lines <- c(lines, paste0("rows only in ", if (side == "base") bn else cn, ": ", .par_count(n)))
        lines <- c(lines, vapply(shown, function(e) paste0("  ", .par_row_label(e)), character(1)))
        if (n > length(shown)) lines <- c(lines, paste0("  ... ", .par_count(n - length(shown)), " more"))
      }
    }
    if (length(r$attrs)) {
      lines <- c(lines, paste0("attribute differences: ", .par_count(length(r$attrs))))
      lines <- c(lines, vapply(r$attrs, function(a) {
        paste0("  ", a$name, " ", a$attr, ": ", .par_json_scalar(a$base), " vs ", .par_json_scalar(a$compare))
      }, character(1)))
    }
    if (length(r$values)) {
      total <- sum(vapply(r$values, function(v) as.numeric(v$n_diff), 0))
      lines <- c(lines, paste0("value differences: ", .par_count(total), " in ",
                               .par_plural(length(r$values), "column")))
      for (v in r$values) {
        head <- paste0("  ", v$name, ": ", .par_plural(v$n_diff, "row"))
        if (!is.null(v$max_abs_diff)) {
          head <- paste0(head, ", max abs diff ", .par_json_scalar(as.double(v$max_abs_diff)))
        }
        lines <- c(lines, head)
        for (d in v$diffs) {
          lines <- c(lines, paste0("    ", .par_row_label(d), ": ", .par_json_scalar(d$base),
                                   " vs ", .par_json_scalar(d$compare)))
        }
        if (v$n_diff > length(v$diffs)) {
          lines <- c(lines, paste0("    ... ", .par_count(v$n_diff - length(v$diffs)), " more"))
        }
      }
    }
  }
  paste0(paste(lines, collapse = "\n"), "\n")
}
