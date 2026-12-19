#'@title Numeric Sequence Computation
#'
#'@description
#' Calculates numerical or complex sequence intermediate values, with some applicability to 1-dimensional discrete maps.
#'
#'@param X symbol. Unnamed. Generic term's definition. Writing style: the rank should always be \strong{n},
#'  the sequence generic term - \strong{s} and the term of rank \strong{n} should be \strong{s\[n\]}, see
#'  Details and Examples
#'@param N integer, length 1. The highest rank in the sequence
#'@param lastval logical, default FALSE, return all values. TRUE, return the \emph{N}th value only
#'@param s1 numeric, complex, or unquoted expression (see Example 2.2). Named. Default, 1. The value or the definition
#'  of the first term in the sequence.
#'@param ... other named arguments passed as name-value or name-expression format (as shown in Example 1.4).
#'
#'@details
#' The intent of this utility is visualization of sequences and is by no means a suggested replacement for more
#' efficient algorithms found in the mathematical libraries. The function starts by detecting the nature of the
#' sequence (recursive or not, real-valued or complex) and by pre-allocating a vector \strong{s}, of corresponding
#' type and \code{length} for intermediate values storage - reason for the generic term with square brackets.
#'
#' NOTE: See References for mathematical definitions of sequences mentioned in Examples.
#'
#' Three factors determine the output type: the definition itself, first term's type, or the type of argument values
#' in the \code{...} list e.g. the presence of a complex component in any of these places yields a complex type output.
#'
#' ## Limits of Convergent Sequences
#' Some sequences converge to a constant value (e.g. Euler's \strong{e}) or, to a function of one or several
#' arguments (e.g. \emph{gamma(z)}). The arguments x, z etc. in the definition must be passed on to \code{...}.
#'
#' ## Dependence of Rank
#' A sequence is \emph{recursive} when current term depends on the values of previous terms. Otherwise the sequence
#' is \emph{non-recursive}. The generic term in non-recursive sequences depends only and explicitly of \code{n} which
#' makes each term independent of others. The generic term in recursive sequences may depend of \code{n} implicitly
#' only e.g. \emph{Fibonacci} sequence or, explicitly and implicitly as e.g. \emph{factorial} sequence. Therefore, when
#' \code{lastval = TRUE}, the last value of non-recursive sequences is calculated directly while on recursive sequences,
#' all values - up to \eqn{s_{N-1}} - are needed for its calculation.
#'
#' A special mention for 1-dimensional, discrete \emph{maps}: they may look recursive on paper but in fact, they are
#' \emph{iterative} mappings of a function to itself \eqn{s_{n+1}} |-> f(\eqn{s_{n}}). The succession of values
#' \eqn{s_{1}}, ..., \eqn{s_{n+1}} is called \emph{orbit} that starts at \eqn{s_{1}}. For this type, \emph{for} loops
#' are used frequently in programming.
#'
#' ## Numeric Overflow
#' Some divergent sequences show numeric overflow at relatively low \code{N} as, for example, the \emph{factorial}
#' sequence (at N ~ 171) or, \emph{Fibonacci} sequence (at N ~ 1477) for which, the overflow may be resolved with big
#' integers. Another approach would require reformulating the definition itself. As shown in "Stirling's sequence" example,
#' writing the definition in \code{X} in terms of \code{log(n)} solves the numeric overflow.
#'
#' ## Time-consuming Computations
#' Where possible, computationally-efficient generic term definitions should be used as they usually decrease the
#' computing time by orders of magnitude. The case for \emph{Gamma sequence} is made in Examples: the base definition
#' (Example 1.3) contains the vector \emph{z / 1:n} which is re-allocated at each iteration while in Example 2.2
#' this term is removed through a recursive relation which leads to reduced computing time.
#'
#' ## Parallel Processing
#' Paralellization is successful on operations having local as well as global hold. Parallel processing may be run
#' on non-recursive sequences where parts of the sequence are distributed to workers. For recursive sequences however the
#' paralellization strategy (when possible) is specific to sequence. For example, \emph{Fibonacci} sequence can be
#' paralellized using a tree-split strategy - the gain is speed, the cost is redundancy. Most of this sequence types however
#' are run sequentially. Mandelbrot fractal can be run easily in parallel (see [future::mandelbrot] demo) on multiple tiles
#' of the parameter space, running the same definition on each tile since the mapping at any point \emph{z} inside the complex
#' domain is independent of neighbors.
#'
#'@keywords numeric
#'@return Double or complex vector.
#'@references
#'
#' - \href{https://mathworld.wolfram.com/GammaFunction.html}{Gamma Function},
#'   \href{https://kconrad.math.uconn.edu/blurbs/analysis/stirling.pdf}{Stirling's Limit},
#'   \href{https://mathworld.wolfram.com/VogelSpiral.html}{Sunflower Spiral},
#'   \href{https://blbadger.github.io/logistic-map.html}{Logistic Map},
#'   \href{https://fractal.garden/}{Enter the fractal garden}
#'
#' - Steven H. Strogatz (2018), Nonlinear Dynamics and Chaos, CRC Press,
#'   \href{https://www.routledge.com/search?kw=978-0-8133-+4910-7}{ISBN}
#'
#'@seealso \link[future]{mandelbrot}, \link[gmp]{bigz}
#'
#'@export
#'
#'@examples
#'
#' if (interactive()) {
#'
#' # 1. Non-recursive sequences
#'
#' # 1.1 Euler's number, e
#' e = exp(1); print(e)                                                 # reference
#' es <- numSeq((1+1/n)^n, 1e4L, TRUE); print(es)
#' all.equal(es, e)
#'
#' # 1.2 Stirling's sequence
#' # The limit of this sequence is 1, providing the Stirling's approximation
#'
#' # 1.2.1 Classic definition term
#' st1 = numSeq(factorial(n)/(((n/e)^n)*sqrt(2*pi*n)), 171, e = exp(1))
#' print(st1[170:171])                                                  # overflow
#'
#' # 1.2.2 Logarithmic term
#' st22 = numSeq(sum(log(1:n)) - n*log(n)+n - 0.5*log(2*pi*n), 171)
#' st2 = exp(st22)
#' print(st2[170:171])                                                  # no overflow
#' all.equal(st1, st2)
#'
#' # 1.3 Gamma function (1) - classic definition term
#' ref = pracma::gammaz(3+1i); print(ref)                               # reference
#' system.time(
#' gs <- numSeq(((1 + n)^z)/(z*prod(1 + z/1:n)), 1e4L, z = 3+1i)        # try N = 1e6L
#' )
#' all.equal(gs[1e4L], ref)
#' # Inefficient, as vector z/1:n is re-allocated at each iteration
#'
#' # 1.4 Vogel's sunflower spiral
#' vo = numSeq(sqrt(n)*exp(1i*n*phi), 300, phi = pi*(3 - sqrt(5)))
#' plot(vo, type = 'l'); dev.new(); plot(vo, pch = 20)                   # both plots in
#'                                                                       # R console
#' # 2. Recursive sequences
#'
#' # 2.1 Fibonacci sequence
#' fs = numSeq(s[n-1] + s[n-2], 1478)
#' print(fs[1476:1477])                                                  # overflow
#'
#' # 2.2 Gamma function (2) - recursive definition term
#' system.time(
#' gse <- numSeq(s[n-1]*(1 + 1/n)^z/(1 + z/n), 1e4L,
#'                               s1 = (1+1)^z/(z*(1 + z)), z = 3+1i)     # try N = 1e6L
#' )
#' isTRUE(all.equal(gs, gse))                                            # TRUE
#' # Vector z/1:n from Example 1.3 was removed through recursive definition
#'
#' # 2.2.1 gamma(n + 1) = n!
#' f = numSeq(n*s[n-1], 4, TRUE)                                         # factorial
#' g = numSeq(s[n-1]*(1 + 1/n)^z/(1 + z/n), 1e5L, TRUE,
#'                               s1 = (1+1)^z/(z*(1 + z)), z = 5)
#' all.equal(f, g)
#'
#' # 3. 1-dimensional maps
#'
#' # 3.1 Newton's fractal single orbit a = 1 + 1i
#' nf = numSeq(s[n-1] - a*(sin(s[n-1]) - 1)/cos(s[n-1]), 1e4L, a = 1+1i)
#' plot(nf, pch = 20)
#'
#' # 3.2 Mandelbrot single orbit c = -0.744 + 0.14i
#' mb = numSeq(s[n-1]^2 + c, 220, s1 = 0, c = -0.744 + 0.14i)
#' plot(mb, pch = 20)
#'
#' # 3.3 Logistic bifurcation diagram
#'
#' # ! May not work with RStudio's "Run examples" button.
#'
#' # The plot shows full-orbit map, including the transient process e.g.
#' # the slow convergence at the bottom-left side of the plot. Each r value
#' # corresponds to an orbit.
#'
#' N = 20L; R = 3e3L; t1 = 0.5
#' v = seq(1, 4, length.out = R)
#' x = rep(v, each = N)
#' y = matrix(NA, nrow = R, ncol = N, byrow = TRUE)
#' count = 0L
#' for (i in v) {
#'          count <- count + 1L
#'     y[count, ]  = numSeq(r*s[n-1]*(1 - s[n-1]), N, s1 = t1, r = i)
#'  }
#' y = t(y)[t(y) != t1]                                 # transpose and remove first term
#' x = x[1:length(y)]
#' plot(x, y, pch = '.', cex = 0.1, xlab = 'r', ylab = 'x', xlim = c(1, 4), ylim = c(0, 1))
#'
#' }
#'

numSeq = function(X, N, lastval = FALSE, s1 = 1, ...) {
       X = if (missing(X)) stop('No generic term!', call. = FALSE) else substitute(X)
  string = grep('(\\[)+', X, value = TRUE)
  if (length(string)) {
       m = unique(unlist(regmatches(string, gregexec('[0-9]', string))))
    delayedAssign('M', as.integer(max(m)))
  } else M = m <- NULL
      s1 = substitute(s1)
   econd = substitute(expr = if (isTRUE(!is.null(M) && any(n <= M))) eval(s1) else eval(X, list(...)))
      ll = substitute(list(...))
       s = if (is.complex(s1)) complex(N) else double(N)
    if (is.null(M) && lastval) {
       n = N
    s[N] = s[n] <- eval(econd, eval(ll))
   } else {
    for (n in 1:N) {
       s[n] <- eval(econd, eval(ll))
    }}
    if (isTRUE(all(Im(s) == 0))) s <- Re(s) else s
    return(if (isTRUE(N > 0L && lastval)) s[N] else s)
  }

