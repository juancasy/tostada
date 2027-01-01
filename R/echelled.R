#' echelled
#'
#' \code{echelled} computes echelle diagram from observed oscillation spectrum
#'
#' This function takes two arguments, a dataframe containing observed
#' frequencies and the periodicity with which the frequencies are to be scaled
#' as
#'          frequency (modulo) periodicity
#'
#' It also includes the option to collapse the diagram, that is, to add up the
#' chosen variable of all the points that fall in the same bin of the folded
#' frequency.
#'
#' @details The collapsed diagram divides the interval from 0 to \code{per} in
#' \code{nbins} equal bins centred at 0, per/nbins, 2 per/nbins... The folded
#' frequency is circular, so the first bin also holds the points just below
#' \code{per}. When \code{per} is not a multiple of the frequency step of the
#' spectrum, the number of points per bin can differ by one cycle.
#'
#' @param df_ospec Dataframe. It must contain at least a column (after
#' the name of sig) that contains the oscillation frequencies. The column amp
#' (amplitudes) is set to 1 if it is missing.
#'
#' @param per Numeric. The value of the periodic pattern with which the
#' frequencies will be sliced.
#'
#' @param collapse Logic. If true, then echelled returns the collapsed diagram
#' using the selected collapsed variable (collvar, default amplitude)
#'
#' @param collvar char. Used only when collapse option is true. Three choices
#' for collapse variable: "a" (default) sums over amplitudes; "sa" sums over
#' frequency x amplitude, and "sa2" sums over (frequency x amplitude)^2, that
#' is, the energy of the mode.
#'
#' @param norm Logic. Used only when collapse option is true. If TRUE, the
#' collapsed variable is divided by its maximum (default no normalisation).
#'
#' @param nbins Integer. Used only when collapse option is true. Number of bins
#' of the folded frequency. By default, one bin per frequency step, which needs
#' an evenly sampled spectrum. Lists of frequencies need an explicit value.
#'
#' @return Dataframe with the columns
#'         sig: (double float) oscillation frequency (frequency units)
#'         amp: (double float) amplitude
#'         ech: (double float) sig modulo per (frequency units)
#'
#' If collapse is true, one row per bin with the columns
#'         sig: lowest frequency in the bin (NA if it is empty)
#'         ech: centre of the bin (frequency units)
#'         samp: sum of the collapsed variable
#'
#' @examples
#' model <- read_filou(system.file("extdata", "filou_rotating.frq",
#'                                 package = "tostada"))
#' radial <- model[model$l == 0, ]
#' echelled(radial, per = l_sep(model, L = 0))
#' echelled(radial, per = l_sep(model, L = 0), collapse = TRUE, nbins = 10)
#'
#' @seealso \code{\link{read_adipls}}, \code{\link{read_losc}},
#'     \code{\link{read_graco}}, and \code{\link{read_gyre}}
#'
#' @export
echelled <- function(df_ospec = NULL,
                     per = NULL,
                     collapse = F,
                     collvar = NULL,
                     norm = NULL,
                     nbins = NULL) {

  if (!any(names(df_ospec) == "sig")) stop("At least 'sig' data must be present")
  if (!is.numeric(per) || length(per) != 1 || !is.finite(per) || per <= 0) {
    stop("'per' must be a positive number")
  }
  if (!any(names(df_ospec) == "amp")) df_ospec$amp <- 1

  df_ech <- df_ospec[, c("sig", "amp")]
  df_ech$ech <- df_ech$sig %% per
  if (!collapse) return(df_ech)

  collvar <- match.arg(collvar, c("a", "sa", "sa2"))
  value <- switch(collvar,
                  a = df_ech$amp,
                  sa = df_ech$sig * df_ech$amp,
                  sa2 = (df_ech$sig * df_ech$amp)^2)

  if (is.null(nbins)) {
    step <- diff(df_ech$sig)
    even <- length(step) > 0 && !anyNA(step) && stats::median(step) > 0 &&
      all(abs(step / stats::median(step) - 1) < 0.05)
    if (!even) {
      stop("The frequencies are not evenly spaced: give the number of bins in 'nbins'")
    }
    nbins <- max(1, round(per / mean(step)))
  }
  if (!is.numeric(nbins) || length(nbins) != 1 || nbins < 1) {
    stop("'nbins' must be a positive integer")
  }
  nbins <- as.integer(nbins)

  # Bin of each point: circular, so the last half bin belongs to the first one
  bin <- factor(round(df_ech$ech / per * nbins) %% nbins,
                levels = seq_len(nbins) - 1)
  samp <- as.numeric(tapply(value, bin, sum))
  samp[is.na(samp) & table(bin) == 0] <- 0
  if (isTRUE(norm)) samp <- samp / max(samp)

  data.frame(sig = as.numeric(tapply(df_ech$sig, bin, min)),
             ech = (seq_len(nbins) - 1) * per / nbins,
             samp = samp)
}
