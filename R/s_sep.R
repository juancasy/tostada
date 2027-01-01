#' s_sep
#'
#' \code{s_sep} calculates the small frequency separation
#'
#' This function takes one argument, a dataframe with the synthetic oscillation
#' spectra read from read_graco, read_adipls, read_gyre, or read_losc, and
#' calculates the small spacing defined as
#'
#'     ss = nu_b - nu_a
#' where
#'     nu_b = nu(n,l); nu_a = nu(n-1,l+2)
#'
#' Note that the provided L is the lowest, so the dataframe must contain the
#' frequencies corresponding to L+2 modes.
#'
#' @param model.df DataFrame
#' @param L Scalar. Lowest degree for which the small separation is calculated
#' @return A vector containing the small separation for the given L, sorted by
#' radial order. Modes are paired by their n. Modes without a partner are left
#' out. In models with rotation (column m) only the modes with m = 0 are used.
#'
#'
#' @examples
#' model <- read_filou(system.file("extdata", "filou_rotating.frq",
#'                                 package = "tostada"))
#' s_sep(model, 0)
#'
#' @seealso \code{\link{l_sep}}
#' @export

s_sep <- function(model.df, L){
  L <- as.numeric(L)
  if (!all(c(L, L + 2) %in% model.df$l)) {
    stop("The model must contain modes with l = ", L, " and l = ", L + 2)
  }
  upper <- central_modes(model.df, L)
  lower <- central_modes(model.df, L + 2)
  partner <- match(upper$n - 1, lower$n)
  (upper$sig - lower$sig[partner])[!is.na(partner)]
}
