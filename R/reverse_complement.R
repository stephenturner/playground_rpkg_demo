#' Reverse complement a DNA sequence
#'
#' This function takes a DNA sequence string and returns its reverse complement.
#' The reverse complement is obtained by first reversing the sequence, then
#' replacing each base with its complement (A↔T, G↔C).
#'
#' @param dna_seq A character string representing a DNA sequence. Should contain
#'   only the characters A, T, G, C (case insensitive).
#'
#' @return A character string representing the reverse complement of the input
#'   DNA sequence.
#'
#' @examples
#' reverse_complement("ATCG")
#' reverse_complement("AAATTTGGGCCC")
#' reverse_complement("atcg")  # Case insensitive
#'
#' @export
reverse_complement <- function(dna_seq) {
  # Input validation
  if (!is.character(dna_seq) || length(dna_seq) != 1) {
    stop("Input must be a single character string")
  }
  
  if (nchar(dna_seq) == 0) {
    return("")
  }
  
  # Convert to uppercase for consistent processing
  dna_seq <- toupper(dna_seq)
  
  # Check for invalid characters
  if (grepl("[^ATGC]", dna_seq)) {
    stop("DNA sequence contains invalid characters. Only A, T, G, C are allowed.")
  }
  
  # Define complement mapping
  complement_map <- c("A" = "T", "T" = "A", "G" = "C", "C" = "G")
  
  # Split sequence into individual characters
  bases <- strsplit(dna_seq, "")[[1]]
  
  # Get complement of each base
  complement_bases <- complement_map[bases]
  
  # Reverse the complement sequence
  reverse_complement_bases <- rev(complement_bases)
  
  # Join back into a single string
  paste(reverse_complement_bases, collapse = "")
}