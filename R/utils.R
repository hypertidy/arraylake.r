`%||%` <- function(a, b) if (is.null(a)) b else a

.chr <- function(x) if (is.null(x)) NA_character_ else as.character(x)

.drop_null <- function(x) x[!vapply(x, is.null, logical(1))]

.al_try <- function(expr, label = "") {
  tryCatch(expr, error = function(e) {
    message(label, ": ", conditionMessage(e))
    NULL
  })
}

.need <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("package '", pkg, "' is required for this function", call. = FALSE)
  }
}
