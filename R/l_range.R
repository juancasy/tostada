#' l_range
#'
#' \code{l_range} determines the common L range for all the
#'     oscillation spectrum as
#'     l_range = (L_min, L_max)
#'
#'
#' This function takes one argument, a dataframe with the synthetic oscillation
#' spectra read from read_graco, read_adipls, read_gyre, or read_losc.
#'
#'
#' @param model.df DataFrame.
#' @return It returns a vector with c(l_min, l_max)
#'
#'
#'
#' @examples
#' model <- read_filou(system.file("extdata", "filou_rotating.frq",
#'                                 package = "tostada"))
#' l_range(model)
#' @seealso \code{\link{n_range}}
#' @export
l_range <- function(model.df) {
  c(min(model.df$l), max(model.df$l))
}
