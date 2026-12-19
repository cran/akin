#'@title Calculate The Number Of Combinations Of String Covering
#'
#'@description Calculates the cardinality of substring family (\emph{the covering}) and returns valid elements.
#'
#'@param x integer, length = 1 or character vector, length > 1, or character string
#'@param valid. logical, default, FALSE. When TRUE, valid substrings are also returned. Requires x as character
#' (length > 1) or string (length = 1)
#'@param wplot logical, FALSE. When TRUE, displays a plot of combinations versus number of characters in string covering
#'
#'@details This function finds the total, the minimum and the maximum number of combinations of individual string
#' covering and returns a subset of valid substrings (i.e. contiguous sequences in string) by retaining only even
#' transpositions with \emph{sequential} values inside the combinations matrix. Very long strings may result in memory
#' allocation error when \code{valid. = TRUE}. Use [fcommon] instead. White space is removed from strings or character
#' vectors.
#'
#' NOTE: Herein, the \emph{covering} represents the substring family of min. 2 characters each that preserves the
#' succession of characters. Hence the use of combinations instead of partial permutations. Valid substrings form
#' a much lower cardinality subset of contiguous sequences (see Example 3).
#'
#'@returns When \code{valid. = FALSE} a prettified named vector showing the total, minimum and maximum number of
#' combinations for respective string covering. When \code{valid. = TRUE}, a named list containing the covering
#' combinations and a character vector of valid substrings having min. 2 characters each. In both cases, a plot is
#' returned when \code{wplot = TRUE}.
#'
#'@seealso [fcommon], \link[RcppAlgos]{comboCount}, \link[RcppAlgos]{comboGeneral}
#'
#'@keywords proteomics
#'
#'@export
#'
#'@examples
#'
#' if (interactive()) {
#'
#' # 1.1 A string
#'  x = 'tyrvvsvltvlhqdwlngkeykck'
#'
#' # 1.2 A vector
#'  y = strsplit(x, '')[[1]]
#'
#' # 1.3 An integer
#'  n = length(y)
#'
#' ll = list(str = x, char = y, int = n)
#' print(t(
#'        sapply(ll, cover)
#'                         ))
#'
#' # 2. Valid substrings with plot
#'
#' d = cover(x, TRUE, TRUE)
#' print(d)                                    # valid substrings
#'
#' # 3. Valid set versus covering
#'
#' # The plot shows 3 combinations of 2-character groups while valid
#' # set e contains 2 sequences of 2 characters each, since substring
#' # "ac" is not a contiguous sequence in x.
#'
#' x = letters[1:3]
#' e = cover(x, TRUE, TRUE)
#' print(e)                                   # valid substrings
#'
#' }
#'

cover = function(x, valid. = FALSE, wplot = FALSE) {
           if (any(!nzchar(x))) stop('\nstring should not be empty!\n', call. = FALSE)
         x = if (any(grepl(' ', x)) && length(x) == 1L) gsub(' ', '', x) else x[!x %in% ' ']
         N = if (is.character(x)) {
             if (length(x) == 1L && nchar(x) > 1L) nchar(x) else if (length(x) > 1L) length(x)
         } else if (is.numeric(x)) as.integer(x)
         if (N <= 2L) stop('string is too short!', call. = FALSE) else xa = 2:(N-1)
         xx = sapply(xa, \(i) as.double(comboCount(N, i)))
         if(wplot && N > 2L) {
          p = eval(plotish)
          on.exit(p, add = TRUE)
         }
         if (!valid.) {
          b = structure(c(sum(xx), min(xx), max(xx)), names = c('total', 'min', 'max'))
         return(format(b, scientific = TRUE, justify = 'none', digits = 3L))
         } else {
         if (is.numeric(x)) stop("no validation for numeric argument!", call. = FALSE)
         xv = if (length(x) == 1L && nchar(x) > 2L) {strsplit(x, '')[[1L]]
              } else if (length(x) > 2L) x
          a = lapply(xa, \(i) comboGeneral(N, i))
          v = if(length(x) > 2L) paste0(x, collapse = '') else x
         mn = listenv()
         for (n in seq(along=xa)) {
                          mn = a[[n]][c(1L, eval(cond)),]
                           v = c(v, apply(eval(cmm), 1L, paste0, collapse = ''))
           }
         return(list('cover' = cover(x), 'valid' = sort.int(unique(v))))
    }
}
