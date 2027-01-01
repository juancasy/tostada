#' Metallicity conversor
#'
#' \code{metalz} returns the conversion from Fe/H to Z and viceversa
#'
#' This function requires at least one argument to work, either the metallicity
#' as Fe/H or as Z. Avoid to modify default values for primordial helium or
#' variation of Y or X with Z (see details in parameter description).
#'
#'
#' @param metallicity Numeric, scalar. Input metallicty value (default Fe/H).
#' @param z Logic, scalar. If TRUE then metallicity is provided as Z (default F).
#' @param ypr Numeric, scalar. Primordial Helium. If not provided,
#'            default is 0.235.
#' @param szx Numeric, scalar. Solar Z/X value. IF not provided,
#'            default is  0.0245
#' @param dydz Numeric, scalar. Dy/Dz value. IF not provided,
#'             default is 2.2
#'
#' @param prec Numeric, scalar. Required output precision (default input
#'             precision). It indicates the number of significant digits in output.
#' @return A numeric vector containing c(X, Y, Z, Fe/H).  If Fe/H is provided
#'         then Z will be returned. Likewise if Z is provided then Fe/H will be
#'         returned.
#'
#' @examples
#' metalz(0)
#' metalz(0.02, z = TRUE)
#' metalz(0, ypr = 0.26, prec = 4)
#'
#' @export
metalz <- function(metallicity, z = FALSE,
                   ypr = NULL,
                   dydz = NULL,
                   szx = NULL,
                   prec = 8) {

  #
  # Input checks
  #
  if (!is.numeric(metallicity) || length(metallicity) != 1) {
    stop("'metallicity' must be a single number", call. = FALSE)
  }
  if (z && metallicity <= 0) stop("Z values must be >0", call. = FALSE)

  #
  # Initialisations & defaults
  #
  my_ypr <- if (is.null(ypr)) 0.235 else ypr
  my_dydz <- if (is.null(dydz)) 2.2 else dydz
  my_szx <- if (is.null(szx)) 0.0245 else szx

  #
  # Computation of Fe/H or Z
  #
  if (z) {
    my_z <- metallicity
    x <- 1 - my_ypr - my_z * (my_dydz + 1)
    if (x <= 0) stop("There is no hydrogen left for that Z", call. = FALSE)
    feh <- log10((my_z / my_szx) * (1 / x))
  } else {
    feh <- metallicity
    my_z <- (1 - my_ypr) / ((1 / (my_szx*10^feh)) + (my_dydz + 1))
  }
  y <- my_dydz*my_z + my_ypr
  x <- 1 - y - my_z
  return(signif(c(x, y, my_z, feh), digits = prec))
}
