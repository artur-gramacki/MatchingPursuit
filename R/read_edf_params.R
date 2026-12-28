#' Reads a selected EDF or EDF+ file and returns signal parameters
#'
#' @description
#' Reads a selected EDF or EDF+ file and returns basic signal parameters
#' (channel names, sampling frequency of each channel, number of samples per channel,
#' and signal duration in seconds). Additional information stored in EDF+ files
#' (such as interrupted recordings or time-stamped annotations) is not used by the
#' package and is therefore not read.
#'
#' @param file Path to the EDF / EDF+ file to be read.
#'
#' @return A data frame containing the basic parameters of the EDF / EDF+ file:
#'
#'  \item{channel_name}{Channel name.}
#'  \item{frequency}{Channel sampling frequency.}
#'  \item{no_of_samples}{Number of samples in the channel.}
#'  \item{length_sec}{Channel duration, in seconds.}
#'
#' @details Reading EDF files requires the optional \code{edf} package.
#' If it is not installed, use \code{install.packages("edf")}.
#'
#' @export
#'
#' @examples
#' if (requireNamespace("edf", quietly = TRUE)) {
#'   file <- system.file("extdata", "EEG.edf", package = "MatchingPursuit")
#'   read_edf_params(file)
#' }
#'
read_edf_params <- function(file) {

  if (!requireNamespace("edf", quietly = TRUE)) {
    stop("Package 'edf' is required to read EDF files. ",
         "Please install it using install.packages('edf').",
         call. = FALSE)
  }

  edf <- edf::read.edf(filename = file, read.annotations = FALSE, header.only = FALSE)
  params <- data.frame()
  n_sigs <- edf[["header.global"]][["n.signals"]]

  for (i in 1:n_sigs) {
    params[i, 1] <- edf[["header.signal"]][[i]]$label
    params[i, 2] <- edf[["header.signal"]][[i]]$samplingrate
    params[i, 3] <- length(edf[["signal"]][[i]][["data"]])
    params[i, 4] <- params[i, 3] / params[i, 2]
  }
  colnames(params) <- c("channel_name", "frequency", "no_of_samples", "length_sec")
  return(params)
}
