#' Print a Message with an ASCII-Art Frog
#'
#' A quirky alternative to \code{\link[base]{print}}: prints the supplied
#' message to standard output alongside a small ASCII-art frog in one of
#' several moods.
#'
#' @param message A character string to display. Defaults to
#'   \code{"Hello Frog!"}.
#' @param mood The frog's mood. One of \code{"default"}, \code{"sleepy"},
#'   \code{"angry"}, \code{"party"}, or \code{"ninja"}. Partial matching is
#'   supported.
#'
#' @return A character string containing the rendered output (message plus
#'   ASCII art), returned invisibly. Useful for tests and for capturing the
#'   output without re-rendering.
#'
#' @examples
#' say()
#' say("Good morning!")
#' say("zzz...", mood = "sleepy")
#' say("Where did it go?", mood = "ninja")
#'
#' @export
say <- function(message = "Hello Frog!",
                mood = c("default", "sleepy", "angry", "party", "ninja")) {
  if (!is.character(message) || length(message) != 1L || is.na(message)) {
    stop("`message` must be a single non-NA character string.", call. = FALSE)
  }
  mood <- match.arg(mood)

  art <- frogs[[mood]]
  rendered <- paste(c(message, art), collapse = "\n")
  cat(rendered, "\n", sep = "")
  invisible(rendered)
}

# Internal: the five frog ASCII variants. The "smile" glyph in the default
# and party frogs is U+203F (UNDERTIE), written with \u escapes so the source
# file stays ASCII-clean for R CMD check.
frogs <- list(
  default = c(
    "     @..@",
    paste0("    ( ", "\u203f\u203f", " )"),
    "   ( >__< )",
    "    ^^  ^^"
  ),
  sleepy = c(
    "     -..-",
    "    ( __ )",
    "   ( ____ )    z z Z",
    "    ^^  ^^"
  ),
  angry = c(
    "     >..<",
    "    (>  <)",
    "   ( <##> )",
    "    ^^  ^^"
  ),
  party = c(
    "       /^\\",
    "      /###\\",
    "     @..@",
    paste0("    ( ", "\u203f\u203f", " )"),
    "   ( >__< )",
    "    ^^  ^^",
    "   *   *   *"
  ),
  ninja = c(
    "    ========",
    "    | @..@ |",
    "    ( ---- )",
    "   ( >__< )",
    "    ^^  ^^"
  )
)
