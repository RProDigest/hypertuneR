#' Ranges to search
#'
#' Describe the values one setting may take, for [HyperSearchCV]. Inside an
#' objective function use the matching methods of a trial instead; see
#' [create_study()].
#'
#' @param low,high Ends of the range, both included.
#' @param log Whether to search on a log scale, for settings where 0.01 to 0.1
#'   matters as much as 10 to 100. `low` must then be above zero.
#' @param step Distance between allowed values, counted from `low`. `NULL` allows
#'   every value. It cannot be used with `log`.
#' @return A range, for the `space` of [HyperSearchCV].
#' @export
#' @examples
#' float_range(0.001, 1000, log = TRUE)
#' int_range(1, 20)
#' choices("linear", "radial")
float_range <- function(low, high, log = FALSE, step = NULL) {
  if (!is_number(low) || !is_number(high) || low > high) {
    fail("low and high must be numbers, with low no larger than high")
  }
  if (!is_flag(log)) fail("log must be TRUE or FALSE")
  if (log && low <= 0) fail("low must be above zero when log = TRUE")
  if (!is.null(step)) {
    if (log) fail("step cannot be used with log = TRUE")
    if (!is_number(step) || step <= 0) fail("step must be a positive number")
    high <- low + step * floor((high - low) / step + 1e-9)
  }
  new_range("float", low = low, high = high, log = log, step = step)
}

#' @rdname float_range
#' @export
int_range <- function(low, high, log = FALSE, step = 1) {
  if (!is_whole(low) || !is_whole(high) || low > high) {
    fail("low and high must be whole numbers, with low no larger than high")
  }
  if (!is_flag(log)) fail("log must be TRUE or FALSE")
  if (!is_whole(step) || step < 1) fail("step must be a positive whole number")
  if (log && step != 1) fail("step cannot be used with log = TRUE")
  if (log && low < 1) fail("low must be at least 1 when log = TRUE")
  high <- low + step * ((high - low) %/% step)
  new_range("int", low = low, high = high, log = log, step = step)
}

#' @rdname float_range
#' @param ... The values to choose between. They can be anything, such as
#'   strings, `NULL` or models.
#' @export
choices <- function(...) {
  values <- list(...)
  if (!length(values)) fail("Give at least one choice")
  new_range("choice", values = values)
}

new_range <- function(type, ...) {
  structure(list(type = type, ...), class = "hypertuneR_range")
}

#' @export
print.hypertuneR_range <- function(x, ...) {
  if (x$type == "choice") {
    cat("<choices: ", paste(vapply(x$values, label, ""), collapse = ", "),
        ">\n", sep = "")
  } else {
    cat("<", x$type, " from ", format(x$low), " to ", format(x$high),
        if (x$log) ", log scale",
        if (!is.null(x$step) && !(x$type == "int" && x$step == 1)) {
          paste0(", step ", format(x$step))
        }, ">\n", sep = "")
  }
  invisible(x)
}

# A short text for a value that may be anything
label <- function(x) {
  if (is.null(x)) return("NULL")
  if (is.atomic(x) && length(x) == 1) return(format(x))
  name <- if (is.environment(x)) x$name
  if (is_string(name)) return(name)
  text <- paste(deparse(x, nlines = 2), collapse = " ")
  if (nchar(text) > 40) paste0(substr(text, 1, 37), "...") else text
}

# Numbers are searched on an inner scale: the log of the value if log = TRUE.
# A range with steps covers half a step either side, so that the end values are
# as likely as the others.
inner <- function(range, x) if (range$log) log(x) else x
half_step <- function(range) (range$step %||% 0) / 2
bounds <- function(range) {
  inner(range, c(range$low, range$high) + c(-1, 1) * half_step(range))
}
outer_value <- function(range, z) {
  x <- if (range$log) exp(z) else z
  if (!is.null(range$step)) {
    x <- range$low + range$step * round((x - range$low) / range$step)
  }
  pmin(pmax(x, range$low), range$high)
}
