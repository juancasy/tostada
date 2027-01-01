#' l_sep
#'
#' \code{l_sep} calculates the large frequency separation
#'
#' This function takes one argument, a dataframe with the synthetic oscillation
#' spectra read from read_graco, read_adipls, read_gyre, or read_losc, and
#' calculates the large spacing defined as the vector
#'    dnu = nu_b - nu_a
#' where
#'    nu_b = nu(n,l); nu_a = nu(n-1,l)
#' Single value result is calculated as
#'    l_sep = median(dnu)
#' When all L are considered then
#'    l_sep = mean(median(dnu,L=0), median(dnu,L=1), ...)
#'
#' The modes do not need to be sorted, and only consecutive radial orders count:
#' a missing mode does not produce a double spacing. In models with rotation (column m) only
#' the modes with m = 0 are used.
#'
#'
#' @param model.df DataFrame
#' @param L Scalar. Mode degree for which the large separation is calculated, If
#' NULL (default) l_sep compute the mean of the all L present in df.
#' @param Lmax Scalar. Maximum L value for which l_sep is calculated. If NULL
#' (default) all L values present are considered.
#' @param n_inf Scalar. Minimum radial order (n) considered. If NULL (default)
#' minimum is calculated using tostada::nrange function
#' @param n_sup Scalar. Maximum radial order (n) considered. If NULL (default)
#' maximum is calculated using tostada::nrange function
#' @param vector Logical. Indicates whether user want a single value or the list
#' of spacings for the indicated L.
#' @return Large separation calculated from frequencies for the chosen L value.
#' If L is not provided then l_sep returns the mean of the medians of all the Dnu(L)
#' When n range is not specified, l_sep uses tostada::n_range function to
#' obtain the minimum and maximum n (common to all L values). Otherwise the
#' Dnu value is calculated within the range (n_min, n_max).
#' When vector = T l_sep gives a vector with
#'  - If no L specified: Dnu(L=0), Dnu(L=1), ...(Dnu(L=Lmax)
#'  - If L specified: dnu_n2-n1, dnu_n3-n2, dnu_n4-n3,...dnu_n-(n-1)
#'
#'
#' @examples
#' model <- read_filou(system.file("extdata", "filou_rotating.frq",
#'                                 package = "tostada"))
#' # median of the large separations of the radial modes
#' l_sep(model, L = 0, n_inf = 2, n_sup = 10)
#' # all of them
#' l_sep(model, L = 0, vector = TRUE)
#'
#' @seealso \code{\link{s_sep}}
#'
#' @export

l_sep <- function(model.df,
                  L = NULL,
                  Lmax = NULL,
                  n_inf = NULL,
                  n_sup = NULL,
                  vector = FALSE
                  ) {
  if (!all(c("n", "l", "sig") %in% names(model.df))) {
    stop("The model must contain the columns 'n', 'l' and 'sig'")
  }
  l_values <- unique(model.df$l)            # get all L values present in model
  nrange <- n_range(model.df)               # get all n common range for all L

  # If nrange is not furnished then we use common nrange for all L
  ninf <- if (is.null(n_inf)) nrange[1] else n_inf
  nsup <- if (is.null(n_sup)) nrange[2] else n_sup
  if (!is.null(Lmax)) l_values <- l_values[l_values <= Lmax]

  if (is.null(L)) {
    dnu_list <- sapply(l_values, function(x) {
      stats::median(mode_spacings(model.df, x, ninf, nsup))
    })
    dnu_value <- mean(dnu_list)
  } else {
    if (!L %in% l_values) stop("There are no modes with l = ", L)
    dnu_list <- mode_spacings(model.df, L, ninf, nsup)
    dnu_value <- stats::median(dnu_list)
  }

  # return result as a vector or as single value
  if (vector) dnu_list else dnu_value
}

# Modes of degree L, sorted by n. In rotating models, only m = 0
central_modes <- function(model.df, L) {
  keep <- model.df$l == L
  if ("m" %in% names(model.df)) keep <- keep & model.df$m == 0
  modes <- model.df[which(keep), c("n", "sig")]
  modes <- modes[order(modes$n), ]
  if (anyDuplicated(modes$n)) {
    warning("Several modes with l = ", L, " share the same n", call. = FALSE)
  }
  modes
}

# Differences between modes of consecutive n. A missing mode leaves no spacing,
# instead of a spacing twice as large
mode_spacings <- function(model.df, L, ninf, nsup) {
  modes <- central_modes(model.df, L)
  modes <- modes[modes$n >= ninf & modes$n <= nsup, ]
  diff(modes$sig)[diff(modes$n) == 1]
}
