#' n_range
#'
#' \code{n_range} determines the common n range for all the L in the
#'     oscillation spectrum as
#'     n = (\code{\link{n_maxmin}}, \code{\link{n_minmax}})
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
#' @return It returns a vector with c(n_maxmin, n_minmax)
#'
#'
#'
#' @examples
#' model <- read_filou(system.file("extdata", "filou_rotating.frq",
#'                                 package = "tostada"))
#' n_range(model)
#' @seealso \code{\link{n_maxmin}}, \code{\link{n_minmax}}
#' @export
n_range <- function(model.df, mono = F) {
  c(n_maxmin(model.df, mono = mono), n_minmax(model.df))
}
