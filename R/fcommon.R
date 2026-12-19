#' @title Identify Common Substrings In A Pair Of Strings
#'
#' @aliases common
#'
#' @description
#'
#' Checks for and identifies substrings that are common to a pair of strings. Alias: \code{common}
#'
#' @param x,y character, length 1 each: a string, such as a protein chain. \code{y} may be missing.
#'   White space is removed
#'
#' @details This utility identifies common substrings in the \code{x, y} pair of strings by isolating identical contiguous
#' sequences of characters in both strings. The sequences are then packed into substrings and validated. All one-character
#' common substrings are removed. When \code{y} is missing, \code{x} is cleaved at each letter, producing all substrings
#' longer than 1 character. Example 1.3 shows that the identified set of common substrings is complete. Example 3 shows
#' application to more than one pair of strings.
#'
#' @returns A sorted character vector of common substrings of min. 2 characters each. When \code{y} is missing from call, a
#' sorted character vector of valid substrings in \code{x} of min. 2 characters each.
#'
#' @keywords proteomics
#'
#' @seealso [cover]
#'
#' @export
#'
#' @examples
#'
#' if (interactive()) {
#'
#'  # 1. Check for common substrings in the pair below
#'
#'  x = 'dvvmtqsplslpvtpgepasiscrssqslaktyrvvsvltvlhqdwlngkeykckvv'
#'  y = 'mtqspltyrvvsvltvlhqdwlngkeykcksnkalpapiektisk'
#'
#' # 1.1 Common substrings
#'  system.time(a <- fcommon(x, y))
#'  print(a)
#'
#' # 1.2 Cleaving (slow on very long strings!)
#'  system.time(aa <- fcommon(x))
#'  system.time(bb <- fcommon(y))
#'  A = sort(intersect(aa, bb))                                # common substrings
#'
#' # 1.3 The set of identified common substrings is complete
#'  identical(a, A)                                            # TRUE
#'
#' # 2. Ways of finding valid substrings
#'
#' x = 'tyrvvsvltvlhqdwlngkeykck'
#'
#' # 2.1. Combinations (may be limited by character length)
#' system.time(am <- cover(x, valid. = TRUE))                  # valid substrings
#'
#' # 2.2 String cleaving
#' system.time(ac <- fcommon(x))                               # valid substrings
#'
#' identical(am, ac)                                           # TRUE
#'
#' # 3. Case for more than one pair of strings
#'
#' # A named list of many strings
#' ll = list(u = 'abcd', v = 'bcdfgh', w = 'abcdeabfgh', y = 'defg', z = 'dfgh')
#'
#' # 3.1 Form all string pairs in ll and find common substrings in each pair
#'
#' # 3.1.a A name for current pair
#' pairName = quote(paste0('the ', x[1], x[2], ' pair', collapse = ''))
#'
#' # 3.1.b Using combn()
#' # utils::combn() works with list type input
#' # Names
#'  names_a = utils::combn(names(ll), 2, FUN = \(x) eval(pairName), simplify = FALSE)
#' # Pairs
#' common_a = utils::combn(ll, 2, FUN = \(x) fcommon(x[1], x[2]), simplify = FALSE)
#' names(common_a) <- names_a
#'
#' # 3.1.c Using comboGeneral()
#' # RcppAlgos::comboGeneral() requires atomic type input
#'     atom = unlist(ll)
#' # Names
#'  names_b = RcppAlgos::comboGeneral(names(ll), 2, FUN = \(x) eval(pairName))
#' # Pairs
#' common_b = RcppAlgos::comboGeneral(atom, 2, FUN = \(x) fcommon(x[1], x[2]))
#'  names(common_b) <- names_b
#'
#'  identical(common_a, common_b)                               # TRUE
#'  print(common_a)                                             # named list
#'
#'  # 3.2 Find which string pairs have 'bcd' or 'fgh', or both substrings in common
#'  as.data.frame(
#'        as.matrix(
#'              rapply(common_b, f = \(i) `[`(i, i %in% c('bcd', 'fgh')), how = 'replace')
#'        )
#'    )
#'}
#'

fcommon = function(x, y) {
                 frec = match.fun(frec)
                 seqv = match.fun(seqv)
                 on.exit(fo <- zu <- zv <- subs <- rez <- NULL, add = TRUE)
              if (missing(y)) {
               if (!nzchar(x)) stop('\nstring should not be empty!\n', call. = FALSE)
                x = if (grepl(' ', x)) gsub(' ', '', x) else x
                            rez = do.call(frec, list(x))
                            rez = sapply(rez, paste0, collapse = '', USE.NAMES = FALSE)
                            rez = rez[which(sapply(rez, grepl, x, useBytes = TRUE, simplify = TRUE))]
                } else {
                    x = as.character(x); y = as.character(y)
              if (!nzchar(x) || !nzchar(y)) stop('\nno string should be empty!\n', call. = FALSE)
                   fo = lapply(list(x, y), \(i) `<-`(i, if(any(grep(' ', i))) gsub(' ', '', i) else i))
                  m.l = which.min(c(nchar(fo[[1L]]), nchar(fo[[2L]])))
                   xv = strsplit(fo[[m.l]], split = '')[[1L]]; yv = strsplit(fo[[-m.l]], split = '')[[1L]]
                    N = max(length(xv), length(yv))
                   xv = append(xv, rep(NA_character_, length(yv) - length(xv)))
                    z = zz = yv
                    m = cbind(xv, z, zz)
                   k0 = list(m[seqv(eval(ii)), 1L]); kk0 = list(m[seqv(eval(jj)), 1L])
                 outl = eval(kl)()
                   zu = if (length(outl)) {vapply(outl, paste0, character(1L), collapse = '', USE.NAMES = FALSE)}
                        else warning('no common substrings!', call. = FALSE)
                   xv = yv = m = k0 = k = kk0 = kk = outl <- NULL
                   zv = sapply(zu, frec, USE.NAMES = FALSE)
                   zv = unique(unlist(zv))
                 subs = lapply(fo, \(s) zv[vapply(zv, grepl, logical(1L), s, useBytes = TRUE)])
                  rez = intersect(subs[[1L]], subs[[2L]])
            }
          sort.int(rez)
      }

