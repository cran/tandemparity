# Build the two tables of a spec/fixtures case file (spec section 9).
case_frames <- function(path) {
  case <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  frame <- function(spec) {
    cols <- lapply(spec$columns, function(vals) {
      if (any(vapply(vals, is.character, TRUE))) {
        vapply(vals, function(v) if (is.null(v)) NA_character_ else v, "")
      } else {
        vapply(vals, function(v) if (is.null(v)) NA_real_ else as.double(v), 0)
      }
    })
    df <- as.data.frame(cols, stringsAsFactors = FALSE, optional = TRUE)
    names(df) <- names(spec$columns)
    map <- c(label = "label", format = "format.sas", informat = "informat.sas", length = "width")
    for (col in names(spec$attrs)) {
      for (a in names(spec$attrs[[col]])) attr(df[[col]], map[[a]]) <- spec$attrs[[col]][[a]]
    }
    df
  }
  opts <- lapply(case$options, function(o) if (is.list(o)) unlist(o) else o)
  list(base = frame(case$base), compare = frame(case$compare), opts = opts)
}
