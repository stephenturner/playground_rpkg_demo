#' Reverse-complement a DNA sequence
#'
#' Computes the reverse complement of a DNA sequence using the mapping
#' A <-> T and C <-> G. Input is case-insensitive; output is uppercase.
#'
#' @param x Character vector of DNA sequences containing only A, C, G, T.
#'
#' @return A character vector of the same length as `x` containing the
#'   reverse-complement sequences in uppercase.
#'
#' @examples
#' reverse_complement("AAAACCCGGT")
#' reverse_complement(c("AT", "cg"))
#'
#' @export
reverse_complement <- function(x) {
  if (!is.character(x)) {
    stop("x must be a character vector of DNA sequences")
  }

  # Map for complement
  comp <- c(A = "T", C = "G", G = "C", T = "A")

  rc_one <- function(s) {
    if (length(s) == 0L) return(NA_character_)
    if (is.na(s)) return(NA_character_)
    s_up <- toupper(s)
    # Allow empty string quickly
    if (identical(s_up, "")) return("")
    chars <- strsplit(s_up, "", fixed = TRUE)[[1L]]
    # Validate characters
    if (!all(chars %in% names(comp))) {
      bad <- unique(chars[!chars %in% names(comp)])
      stop(
        sprintf(
          "Invalid DNA character(s): %s. Allowed: A, C, G, T",
          paste(bad, collapse = ", ")
        )
      )
    }
    comped <- unname(comp[chars])
    paste(rev(comped), collapse = "")
  }

  # Avoid attaching names from character inputs
  vapply(x, rc_one, character(1L), USE.NAMES = FALSE)
}
