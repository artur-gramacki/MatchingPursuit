#' Get required external software localization
#'
#' @description
#' Returns \strong{Enhanced Matching Pursuit Implementation} binary locations for
#' the following operating systems: Windows, Linux, macOS-arm64.
#'
#' @return
#' A list containing:
#' \itemize{
#'   \item \code{url}: URL of the EMPI binary archive,
#'   \item \code{fname}: archive file name.
#' }
#' Returns \code{NULL} if no compatible EMPI binary
#' is available for the detected platform.
#'
#' @seealso
#' \code{\link{empi_check}},
#' \code{\link{empi_install}},
#' \code{\link{empi_execute}},
#' \code{\link{plot.mp}}
#'
#' @export
#'
#' @examples
#' sys <- Sys.info()[["sysname"]]
#' mach <- Sys.info()[["machine"]]
#'
#' if (sys %in% c("Windows", "Linux") ||
#'     (sys == "Darwin" && mach == "arm64")) {
#'   empi_locate()
#' }
#'
empi_locate <- function() {

  sys <- Sys.info()[["sysname"]]
  mach <- Sys.info()[["machine"]]

  if (sys == "Windows") {

    url <- "https://github.com/develancer/empi/releases/download/1.0.4/empi-1.0.4-windows-x64.zip"
    fname <- "empi-1.0.4-windows-x64.zip"

  } else if (sys == "Linux") {

    url <- "https://github.com/develancer/empi/releases/download/1.0.4/empi-1.0.4-linux-x64.zip"
    fname <- "empi-1.0.4-linux-x64.zip"

  } else if (sys == "Darwin") {

    if (mach != "arm64") {
      message("EMPI 1.0.4 is not available for macOS ", mach, ".")
      return(invisible(NULL))
    }

    url <- "https://github.com/develancer/empi/releases/download/1.0.4/empi-1.0.4-macos-arm64.zip"
    fname <- "empi-1.0.4-macos-arm64.zip"

  } else {
    message("Unsupported operating system: ", sys)
    return(invisible(NULL))
  }

  list(
    url = url,
    fname = fname
  )
}
