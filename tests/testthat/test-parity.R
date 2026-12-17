find_fixtures <- function() {
  d <- normalizePath(testthat::test_path(), mustWork = FALSE)
  for (i in 1:6) {
    cand <- file.path(d, "spec", "fixtures")
    if (dir.exists(cand)) return(cand)
    d <- dirname(d)
  }
  ext <- system.file("extdata", package = utils::packageName())
  if (nzchar(ext) && length(list.files(ext, "case[.]json$"))) return(ext)
  NULL
}
FX <- find_fixtures()

read_bytes <- function(p) readBin(p, "raw", file.info(p)$size)

cases <- if (is.null(FX)) character(0) else sub("[.]case[.]json$", "", list.files(FX, "[.]case[.]json$"))

test_that("fixtures are found", {
  skip_if(is.null(FX), "fixtures not available")
  expect_gte(length(cases), 9)
})

for (cs in cases) {
  test_that(paste("case:", cs), {
    f <- case_frames(file.path(FX, paste0(cs, ".case.json")))
    res <- do.call(parity_compare, c(list(f$base, f$compare), f$opts))
    out <- tempfile(fileext = ".json")
    parity_write(res, out)
    expect_identical(read_bytes(out), read_bytes(file.path(FX, paste0(cs, ".result.json"))))
    expect_identical(charToRaw(enc2utf8(parity_report(res))),
                     read_bytes(file.path(FX, paste0(cs, ".report.txt"))))
    back <- parity_read(out)
    expect_identical(parity_report(back), parity_report(res))
    expect_identical(parity_report(out), parity_report(res))
    out2 <- tempfile(fileext = ".json")
    parity_write(back, out2)
    expect_identical(read_bytes(out2), read_bytes(out))
  })
}

test_that("expect_parity passes and fails", {
  a <- data.frame(X = c(1, 2))
  expect_success(expect_parity(a, a))
  expect_failure(expect_parity(data.frame(X = c(1, 2.5)), a), "NOT EQUAL [(]expected vs actual[)]")
})

test_that("dates compare as SAS values", {
  base <- data.frame(D = c(21915, NA), T = c(1893499200, 0), TM = c(3600, 59))
  comp <- data.frame(D = as.Date(c("2020-01-01", NA)),
                     T = as.POSIXct(c("2020-01-01 12:00:00", "1960-01-01 00:00:00"), tz = "UTC"))
  comp$TM <- as.difftime(c(3600, 59), units = "secs")
  expect_true(parity_compare(base, comp)$equal)
})

test_that("logical, integer and factor", {
  base <- data.frame(L = c(1, 0), I = c(1, 2), F = c("a", "b"), stringsAsFactors = FALSE)
  comp <- data.frame(L = c(TRUE, FALSE), I = 1:2, F = factor(c("a", "b")))
  expect_true(parity_compare(base, comp)$equal)
})

test_that("time zones compare as wall-clock time", {
  base <- data.frame(T = 1893499200)
  comp <- data.frame(T = as.POSIXct("2020-01-01 12:00:00", tz = "Asia/Tokyo"))
  expect_true(parity_compare(base, comp)$equal)
})

test_that("infinite values", {
  res <- parity_compare(data.frame(X = c(Inf, 1)), data.frame(X = c(Inf, Inf)))
  expect_equal(res$values[[1]]$n_diff, 1L)
  out <- tempfile()
  parity_write(res, out)
  expect_true(any(grepl("\"compare\": \"Infinity\"", readLines(out), fixed = TRUE)))
})

test_that("bad options", {
  df <- data.frame(A = 1)
  expect_error(parity_compare(df, df, keys = "NOPE"), "not a column")
  expect_error(parity_compare(df, df, method = "fuzzy"))
  expect_error(parity_compare(df, df, attrs = "colour"), "attrs")
  expect_error(parity_compare(df, df, tolerance = -1), "tolerance")
  expect_error(parity_compare(df, df, max_diffs = -1), "max_diffs")
})

test_that("key type mismatch and duplicate keys", {
  expect_error(parity_compare(data.frame(K = "1"), data.frame(K = 1), keys = "K"), "different types")
  expect_error(parity_compare(data.frame(K = c("a", "a")), data.frame(K = "a"), keys = "K"),
               "duplicate key K=\"a\"", fixed = TRUE)
})

test_that("name clash and unsupported types", {
  df <- data.frame(a = 1, A = 2)
  expect_error(parity_compare(df, df), "clash")
  bad <- data.frame(X = I(list(1:2)))
  expect_error(parity_compare(bad, bad), "unsupported")
})

test_that("empty frames are equal", {
  df <- data.frame(A = numeric(0))
  res <- parity_compare(df, df)
  expect_true(res$equal)
  expect_equal(lengths(regmatches(parity_report(res), gregexpr("\n", parity_report(res)))), 2)
})

test_that("large counts in the report are plain integers (#3)", {
  n <- 100000
  res <- parity_compare(data.frame(X = rep(0, n)), data.frame(X = rep(1, n)), max_diffs = 0)
  expect_identical(parity_report(res), paste0(
    "parity: NOT EQUAL (base vs compare)\n",
    "rows: 100000 vs 100000; columns: 1 vs 1\n",
    "value differences: 100000 in 1 column\n",
    "  X: 100000 rows, max abs diff 1\n",
    "    ... 100000 more\n"))
  # the same report from a result read back from JSON
  p <- tempfile(fileext = ".json")
  parity_write(res, p)
  expect_identical(parity_report(p), parity_report(res))
})

test_that("zero-row tables with a character key (#4)", {
  e <- data.frame(K = character(0), X = numeric(0))
  expect_true(parity_compare(e, e, keys = "K")$equal)
  res <- parity_compare(e, data.frame(K = "a", X = 1), keys = "K")
  expect_identical(res$rows$n_only_base, 0L)
  expect_identical(res$rows$only_compare, list(list(row = 1L, keys = list(K = "a"))))
  expect_true(endsWith(parity_report(res), "rows only in compare: 1\n  K=\"a\"\n"))
  parity_write(res, tempfile(fileext = ".json"))
})

test_that("datetimes after 2262-04-11 (#8, mirrors the Python unit test)", {
  base <- data.frame(T = c(0, 1893499200, NA, 10729411200))
  comp <- data.frame(T = as.POSIXct(c("1960-01-01 00:00:00", "2020-01-01 12:00:00", NA,
                                      "2300-01-01 00:00:00"), tz = "UTC"))
  expect_true(parity_compare(base, comp)$equal)
})

test_that("fractional datetimes at microseconds (#5)", {
  # .484 is not exact as a POSIXct double; the SAS value must still be 416195046.484
  t <- data.frame(T = .POSIXct(c(100575846.484, 4e-7, 6e-7,
                                 -4e-7, -618105600 + 0.25), tz = "UTC"))
  want <- c(416195046.484, 315619200, 315619200.000001, 315619200, -302486400 + 0.25)
  expect_true(parity_compare(data.frame(T = want), t, tolerance = 0)$equal)
  res <- parity_compare(data.frame(T = rep(0, 5)), t, max_diffs = 1)
  expect_identical(res$values[[1]]$diffs[[1]]$compare, 416195046.484)
  p <- tempfile(fileext = ".json")
  parity_write(res, p)
  expect_true(any(grepl("\"compare\": 416195046.484", readLines(p), fixed = TRUE)))
})

test_that("a repeated key counts once (#6)", {
  b <- data.frame(ID = c("a", "b"), X = c(1, 2))
  c <- data.frame(ID = c("a", "b"), X = c(1, 3))
  res <- parity_compare(b, c, keys = c("ID", "id"))
  expect_identical(res$options$keys, list("ID"))
  expect_identical(res$values[[1]]$diffs[[1]]$keys, list(ID = "b"))
  p <- tempfile(fileext = ".json")
  parity_write(res, p)
  expect_identical(sum(grepl("\"ID\": \"b\"", readLines(p), fixed = TRUE)), 1L)
  expect_true(grepl("; keys: ID\n", parity_report(res), fixed = TRUE))
})

test_that("a column without values takes the other kind (#7, mirrors Python)", {
  expect_true(parity_compare(data.frame(D = c(NA_real_, NA)), data.frame(D = as.Date(c(NA, NA))))$equal)
  res <- parity_compare(data.frame(D = as.Date(c("2020-01-01", NA))), data.frame(D = as.Date(c(NA, NA))))
  expect_length(res$columns$type_mismatch, 0)
  expect_null(res$values[[1]]$diffs[[1]]$compare)
  expect_true(parity_compare(data.frame(D = numeric(0)), data.frame(D = as.Date(character(0))))$equal)
  # a column with no value takes the other kind, in every type, both ways (as in Python)
  res <- parity_compare(data.frame(X = NA_real_), data.frame(X = "a"))
  expect_length(res$columns$type_mismatch, 0)
  expect_identical(res$values[[1]]$diffs[[1]], list(row = 1L, keys = NULL, base = "", compare = "a"))
  expect_null(parity_compare(data.frame(X = 1), data.frame(X = NA_character_))$values[[1]]$diffs[[1]]$compare)
  expect_true(parity_compare(data.frame(X = character(0)), data.frame(X = numeric(0)))$equal)
  expect_length(parity_compare(data.frame(X = 1), data.frame(X = "a"))$columns$type_mismatch, 1)
})

test_that("method must match exactly (#9)", {
  df <- data.frame(A = 1)
  for (m in c("abs", "rel", "MIXED", "mix")) {
    expect_error(parity_compare(df, df, method = m), "method must be one of mixed, absolute, relative",
                 fixed = TRUE)
  }
  expect_identical(parity_compare(df, df)$options$method, "mixed")
  expect_identical(parity_compare(df, df, method = "relative")$options$method, "relative")
})

test_that("parity_read skips a UTF-8 byte-order mark silently (#9)", {
  res <- parity_compare(data.frame(X = 1), data.frame(X = 2), names = c("\u00e9", "b"))
  plain <- tempfile(fileext = ".json")
  parity_write(res, plain)
  bom <- tempfile(fileext = ".json")
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), readBin(plain, "raw", file.info(plain)$size)), bom)
  expect_no_warning(back <- parity_read(bom))
  expect_identical(parity_report(back), parity_report(res))
  expect_identical(back$base$name, "\u00e9")
})

test_that("column case is folded for ASCII letters only (#9)", {
  b <- data.frame(1, 1, 1)
  names(b) <- c("Stra\u00dfe", "H\u00f6he", "aBc")
  c <- data.frame(1, 1, 1)
  names(c) <- c("STRASSE", "H\u00d6HE", "AbC")
  res <- parity_compare(b, c)
  expect_identical(res$columns$only_base, list("Stra\u00dfe", "H\u00f6he"))
  expect_identical(res$columns$only_compare, list("STRASSE", "H\u00d6HE"))
  expect_true(parity_compare(data.frame(stra = 1), data.frame(STRA = 1), keys = "Stra")$equal)
})
