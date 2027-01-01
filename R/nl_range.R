#' nl_range
#'
#' \code{nl_range} determines the common L range for all the
#'     oscillation spectrum as
#'     nl_range = (n_min, n_max) & (L_min, L_max)
#'
#'
#' This function takes one argument, a dataframe with the synthetic oscillation
#' spectra read from read_graco, read_adipls, read_gyre, or read_losc.
#'
#'
#' @param model.df dataframe
#' @param mono logical option (default FALSE) to calculate minimum n value
#' from which the n vector is monotonic (i.e. diff(n)=1).
#'
#' @return It returns a vector with c(l_min, l_max, n_min, n_max)
#'
#'
#'
#' @examples
#' model <- read_filou(system.file("extdata", "filou_rotating.frq",
#'                                 package = "tostada"))
#' nl_range(model)
#' @seealso \code{\link{n_range}}, \code{\link{l_range}}
#' @export
nl_range <- function(model.df, mono = F) {
  c(l_range(model.df), n_range(model.df, mono = mono))
}
