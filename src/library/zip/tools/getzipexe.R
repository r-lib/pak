if (getRversion() < "3.3.0") {
  setInternet2()
}

url <- "https://raw.githubusercontent.com/rwinlib/zip/master/zip.exe"
dest <- "../tools/zip.exe"

if (!file.exists(dest)) {
  tmp <- paste0(dest, ".tmp")
  tries <- 5
  for (i in seq_len(tries)) {
    warns <- character()
    err <- tryCatch(
      withCallingHandlers(
        {
          status <- download.file(url, tmp, quiet = TRUE, mode = "wb")
          if (status != 0) {
            stop("download.file() returned status ", status)
          }
          if (!file.exists(tmp) || file.size(tmp) == 0) {
            stop("downloaded file is empty")
          }
          NULL
        },
        warning = function(w) {
          warns <<- c(warns, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) {
        paste(c(conditionMessage(e), warns), collapse = "\n  ")
      }
    )
    if (is.null(err)) {
      file.rename(tmp, dest)
      break
    }
    unlink(tmp)
    if (i == tries) {
      stop("Failed to download zip.exe after ", tries, " tries: ", err)
    }
    wait <- min(60, 5 * 2^(i - 1))
    message(
      "Failed to download zip.exe (try ", i, "/", tries, "): ", err,
      "\nRetrying in ", wait, "s"
    )
    Sys.sleep(wait)
  }
}

invisible(file.copy(dest, "tools/zip.exe", overwrite = TRUE))
