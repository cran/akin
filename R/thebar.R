#'@title Add An Activity Bar To Functions
#'
#'@description Adds an unnormalized progressing bar to functions (no percentage shown).
#'
#'@param FUN name or character. A function's name. When \code{FUN} comes from a package outside
#'  the \code{search()} path, either use \code{package::FUN} or load the package
#'@param ... arguments to \code{FUN}. Symbol type argument values must be quoted (see Example)
#'@param allowMsg logical. Default FALSE, \code{FUN}'s messages are suppressed. Supersedes
#'  argument \code{verbose = TRUE} if this is a formal with default \code{TRUE} value or if is
#'  present in call. Should always be named
#'@param wait integer. Polling time in milliseconds. Default 150 milliseconds. The shorter
#'  the \code{wait} time the longer the bar. Should always be named
#'
#'@details
#' It has the same utility as a \emph{spinner} and is intended for console. Some loss in execution
#' speed is expected. Recommended for long run times in interactive sessions.
#'
#' NOTE: This utility uses background processing. Check "Security Considerations" in \strong{callr}
#' package documentation.
#'
#'@returns
#' Displays a progressing simple bar during \code{FUN}'s run time. When allowed, messages are displayed.
#' Errors and warnings are always displayed. Rendered plots (i.e. obtained with graphic devices) are not
#' displayed but can be saved to disk if \code{FUN} has this capability.
#'
#'@keywords accessory
#'
#' @export
#'
#' @examples
#'
#' if (interactive()) {
#'
#' # 1. Quoting symbol values
#' A = {set.seed(123); rbinom(9, 3, 0.5)}
#' print(A)
#'
#' # 1.a The original function
#' a = score(A, how = stdev)
#' print(a)
#'
#' # 1.b Quoted argument
#' b = thebar(score, x = A, how = 'stdev')                 # activity bar
#'
#' identical(a, b)                                         # TRUE
#'
#' # 1.c Default symbol argument
#' c = thebar(score, x = A, how = stdev)                   # Error
#'
#' }
#'

 thebar = function(FUN, ..., allowMsg = FALSE, wait = 1.5e2) {
            FUN = match.fun(FUN)
           dots = if(...length()) match.call(expand.dots = FALSE)$...
                  else stop("no arguments in FUN's call!", call. = FALSE)
            n.d = length(dots)
             mc = lapply(dots, eval)
             nf = names(formals(FUN)[1:n.d])
             names(mc) <- nf
            prc = r_bg(function(FUN, mc, pdf) {
                                     options(device = function(...) pdf(NULL, ...))
                                     do.call(FUN, mc)
           }, args = list(FUN, mc, pdf), user_profile = FALSE, supervise = TRUE)
           repeat{
                  if ('timeout' %in% prc$poll_io(wait)['process']) cat('-', 'o', sep = '', '\b') else break
                  flush.console()
           }
            out = if (isFALSE(prc$is_alive())) prc$get_result() else {
                                                                     prc$wait()
                                                                     prc$get_result()
                                                                     }
   exitRules(prc, allowMsg)
   return(out)
 }
