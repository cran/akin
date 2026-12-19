#' @title Functional Utilities For Data Processing
#' @name akin-package
#' @aliases akin-package
#'
#' @description
#' This package is utilitarian and intended for interactive work, having a relatively large number of informative messages
#' produced by most functions. Designed for large and very large data files, the package employs data.table, list environments,
#' sparse matrices, C++ combinatorial methods and background processing in few places.
#' Users could try thread optimization, memoisation or, parallel processing, as these techniques were outside the scope.
#'
#' The package covers several areas of data processing: sequential reading and writing of large data files, data tiling - suited
#' for operations with local as well as global hold - stratified, proportional, random or probabilistic data sampling, data
#' normalization and thresholding, numeric sequences with some application to 1-dimensional discrete maps, substring location
#' inside strings e.g. peptides inside protein chains, common substrings identification inside long strings and location-tabulation
#' of amino acids, modifications or their associated monoisotopic masses inside modified peptides, with no pretense of exhausting
#' the wide variety of protein mass spectrometry data representation and style.
#'
#' Comments and suggestions regarding tricky situations are provided wherever needed and however brief. Examples should be run
#' individually in the \code{R} console. Suppression of messages should be avoided.
#'
"_PACKAGE"

NULL


