#' Verifies the MD5 checksum of a downloaded EMPI archive
#'
#' @param dest Path to the downloaded archive.
#' @return Invisibly returns \code{TRUE} if checksum verification succeeds.
#' @noRd
#'
check_checksum <- function (dest) {

  checksums <- c(
    "empi-1.0.4-windows-x64.zip" = "8f232a33a73ea9f00f4fc92025f2aef1",
    "empi-1.0.4-linux-x64.zip"   = "1cabb00fe37db7e2e9fc175004e03871",
    "empi-1.0.4-macos-arm64.zip" = "f284baf481faabbceea4f0d44c8a749a"
  )

  fname <- basename(dest)

  if (!fname %in% names(checksums)) {
    stop("Unknown file name: cannot verify checksum.")
  }

  hash <- unname(tools::md5sum(dest))

  if (hash != checksums[[fname]]) {
    stop("Checksum verification failed. The downloaded file may be corrupted or incomplete.")
  }

  message("Checksum is correct.")

  invisible(TRUE)
}
