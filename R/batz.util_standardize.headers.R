#' Standardize a vector of header names (internal helper)
#'
#' Converts header names to snake_case so incoming headers can be matched
#' regardless of spacing, punctuation or case. Used by \code{batz} functions
#' that load files or accept outside data frames, before any matching,
#' selecting or renaming.
#'
#' @param x Character vector (or something coercible to one) of header names.
#'
#' @details
#' Steps, in order:
#' \itemize{
#'   \item trim leading and trailing whitespace;
#'   \item replace every run of non-alphanumeric characters (spaces,
#'     punctuation, symbols, including \code{"."}) with one underscore;
#'   \item drop a leading or trailing underscore;
#'   \item lower-case the result.
#' }
#' Word boundaries are kept as underscores, so \code{"Project Code"} becomes
#' \code{"project_code"}, not \code{"projectcode"}. Not exported.
#'
#' @return A character vector the same length as \code{x}, in snake_case.
#'
#' @examples
#' \dontrun{
#' standardize.headers(c("Project Code", "  Date of Deployment ", "X", "MIC0 TYPE"))
#' # -> "project_code"  "date_of_deployment"  "x"  "mic0_type"
#' }
#'
#' @seealso \code{\link{canonicalize.headers}}, \code{\link{snake.headers}}
#' @keywords internal
standardize.headers <- function(x) {
  x <- trimws(as.character(x))
  x <- gsub("[^A-Za-z0-9]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  tolower(x)
}

#' Canonicalize a data frame's headers against a required-header list
#' (internal helper)
#'
#' Matches the columns of \code{df} to a list of required header names while
#' treating \code{"."}, \code{"_"}, spaces and case as equivalent, renames each
#' matched column to its \code{required} spelling, and reports what is missing.
#'
#' @param df A data frame.
#' @param required Character vector of header names, in the calling
#'   function's own spelling (e.g. dot-separated), that \code{df} should have.
#'
#' @details
#' Both \code{names(df)} and \code{required} are passed through
#' \code{\link{standardize.headers}} only to match them; the standardized form
#' is never used as a column name. A column that matches is renamed to the
#' \code{required} spelling (e.g. \code{"date_mon"} becomes \code{"date.mon"}),
#' so the calling function can use its usual names. Columns not named in
#' \code{required} are left unchanged. Only the local copy of \code{df} is
#' changed.
#'
#' \strong{Corrected spellings.} Headers whose spelling was corrected
#' (\code{schedual1} to \code{schedule1}, \code{schedual2} to \code{schedule2})
#' are matched under either spelling: a column with the old spelling counts as
#' the corrected header when the corrected one is not already present.
#'
#' Used by the plot, plot-frame and summary functions, e.g.
#' \code{\link{batz.generate.pltfr_bat.calls}},
#' \code{\link{batz.plot.bar_activity.site}},
#' \code{\link{batz.plot.barfloat_detect.1st.last}} and
#' \code{\link{batz.generate_suntimes.arulist}}.
#'
#' @return A list with \code{$df} (\code{df} with every matched column renamed
#'   to its \code{required} spelling) and \code{$missing} (the entries of
#'   \code{required}, in their own spelling, with no match in \code{names(df)}).
#'
#' @examples
#' \dontrun{
#' df <- data.frame(date_mon = "1", spp_id = "epfu", obs = 1)
#' canonicalize.headers(df, c("date.mon", "spp.id", "obs", "vetting.type"))
#' # $df has columns date.mon, spp.id, obs
#' # $missing is "vetting.type"
#' }
#'
#' @keywords internal
canonicalize.headers <- function(df, required) {
  std.have <- standardize.headers(names(df))
  ## 2026-10-28: an old (misspelled) header stands in for its corrected one
  fix <- headers.corrected()
  for (k in seq_len(nrow(fix))) {
    std.new <- standardize.headers(fix$header.new[k])
    j <- which(std.have == standardize.headers(fix$header.old[k]))
    if (length(j) > 0 && !(std.new %in% std.have)) std.have[j[1]] <- std.new
  }
  std.want <- standardize.headers(required)
  idx <- match(std.want, std.have)
  found <- !is.na(idx)
  names(df)[idx[found]] <- required[found]
  list(df = df, missing = required[!found])
}

#' Headers whose spelling was corrected (internal)
#'
#' Returns a data frame with \code{$header.old} (old spelling, still accepted
#' by \code{canonicalize.headers()}) and \code{$header.new} (corrected
#' spelling): \code{schedual1}/\code{schedule1} and
#' \code{schedual2}/\code{schedule2}.
#' @keywords internal
#' @noRd
headers.corrected <- function() batz.db("headers.corrected")   # table: Batz_reference_db, tab DB_headers.corrected

#' Convert Batz (dot-style) header names to snake_case (internal helper)
#'
#' Replaces every \code{"."} in a header name with \code{"_"}. Nothing else
#' changes: case, existing underscores and other characters are kept. This is
#' how \code{$name.snake} in the Batz reference tables (tab
#' \code{Header.names}) is derived from \code{$name.standard}, and it is used
#' for the \code{snake_case = TRUE} output option of \code{batz} functions.
#' To match raw incoming headers use \code{\link{standardize.headers}}
#' instead (it also lower-cases and replaces spaces and punctuation).
#'
#' @param x Character vector of header names.
#' @return \code{x} with every \code{"."} replaced by \code{"_"}.
#' @examples
#' \dontrun{
#' snake.headers(c("aru.name", "date.monitoringnight", "GlobalID", "microphone.orientation_vertical"))
#' # -> "aru_name" "date_monitoringnight" "GlobalID" "microphone_orientation_vertical"
#' }
#' @keywords internal
snake.headers <- function(x) {
  gsub(".", "_", as.character(x), fixed = TRUE)
}

#' Give a table's headings their Batz standard spelling (internal)
#'
#' A heading that differs from a Batz heading only in ".", "_", spaces,
#' punctuation or capitals gets the standard spelling: \code{default_value}
#' -> \code{default.value}, \code{date_monitoringnight} ->
#' \code{date.monitoringnight}. The standard headings are
#' \code{$name.standard} of Batz_reference_db tab \code{Header.names} and the
#' headings of the Survey123 forms. A heading that is not one of them, one
#' whose standard spelling is already in the table, and \code{common_name} are
#' left as they are.
#' \code{batz.prep_load.files()} loads every heading with "_", so each
#' function with a table input calls this first.
#'
#' @param x A data frame, a list of them (every level is done), or anything
#'   else (returned unchanged).
#' @keywords internal
#' @noRd
util_headers.std <- function(x) {
  if (is.data.frame(x)) {
    v <- util_headers.vocab(); n <- names(x); k <- standardize.headers(n)
    new <- unname(v[k]); i <- which(!is.na(new) & new != n & !new %in% n & !duplicated(k))
    if (length(i)) names(x)[i] <- new[i]
    ## fig.list columns whose values are headings
    for (h in intersect(c("plot.group", "plot.set_label.header", "plot.set_border.header"), names(x))) x[[h]] <- util_headers.name(x[[h]])
    return(x)
  }
  if (is.list(x) && (is.null(attr(x, "class")) || identical(class(x), "list"))) for (i in seq_along(x)) if (is.list(x[[i]])) x[[i]] <- util_headers.std(x[[i]])
  x
}

#' The Batz standard spelling of headings given as text (internal)
#'
#' For arguments and fig.list cells that name a column (\code{spp.id =
#' "manid_sb"}); text that is not a Batz heading is returned unchanged.
#'
#' @param x Character vector (anything else is returned unchanged).
#' @keywords internal
#' @noRd
util_headers.name <- function(x) {
  if (!is.character(x) || !length(x)) return(x)
  v <- unname(util_headers.vocab()[standardize.headers(x)])
  i <- !is.na(v) & !is.na(x); x[i] <- v[i]
  x
}

## standardize.headers() spelling -> standard spelling, headings with "." or "_" only; made once a session
HEADERS_STATE <- new.env(parent = emptyenv())
util_headers.vocab <- function() {
  if (is.null(HEADERS_STATE$v)) {
    h <- c(batz.db("header.names")$name.standard, unlist(lapply(c("s123.forms.quad", "s123.forms.habitat", "s123.forms.service", "s123.forms.capture"), function(d) batz.db(d)$batz.headers)))
    h <- unique(h[!is.na(h) & grepl("[._]", h) & !grepl("[^A-Za-z0-9._]", h)]); k <- standardize.headers(h)
    ## two spellings: the one with "." is the survey heading; common.name / common_name are two lists, left alone
    h <- h[order(!grepl(".", h, fixed = TRUE))]; k <- standardize.headers(h)
    two <- duplicated(k) | k == "common_name"
    HEADERS_STATE$v <- stats::setNames(h[!two], k[!two])
  }
  HEADERS_STATE$v
}
