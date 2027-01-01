#' @keywords internal
"_PACKAGE"

`%||%` <- function(a, b) if (is.null(a)) b else a

utils::globalVariables(".data")

is_number <- function(x) is.numeric(x) && length(x) == 1 && is.finite(x)
is_whole <- function(x) is_number(x) && x == floor(x)
is_flag <- function(x) is.logical(x) && length(x) == 1 && !is.na(x)
is_string <- function(x) is.character(x) && length(x) == 1 && !is.na(x)
fail <- function(...) stop(..., call. = FALSE)

as_table <- function(x) {
  if (requireNamespace("tibble", quietly = TRUE)) tibble::as_tibble(x) else x
}

# A function that evaluates code with a stream of random numbers of its own, and
# leaves the caller's stream as it was.
new_stream <- function(seed) {
  state <- NULL
  function(code) {
    old <- globalenv()$.Random.seed
    on.exit({
      state <<- globalenv()$.Random.seed
      if (is.null(old)) {
        rm(list = ".Random.seed", envir = globalenv())
      } else {
        assign(".Random.seed", old, envir = globalenv())
      }
    })
    if (is.null(state)) {
      set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
               sample.kind = "Rejection")
    } else {
      assign(".Random.seed", state, envir = globalenv())
    }
    force(code)
  }
}
with_seed <- function(seed, code) new_stream(seed)(code)
