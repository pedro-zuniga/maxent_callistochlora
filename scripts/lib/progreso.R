# Mensajes de avance visibles en terminal (Cursor / RStudio / Rscript).
# cat() a stdout + flush: message() a veces se bufferiza.

avance <- function(txt) {
  line <- paste0("[", format(Sys.time(), "%H:%M:%S"), "] ", txt, "\n")
  cat(line, file = stdout())
  flush(stdout())
  invisible(TRUE)
}

descargar_con_progreso <- function(url, dest) {
  avance(paste("Descargando", basename(dest)))
  avance(paste("  URL:", url))
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)

  curl_bin <- Sys.which("curl.exe")
  if (!nzchar(curl_bin)) curl_bin <- Sys.which("curl")

  ok <- FALSE
  if (nzchar(curl_bin)) {
    avance("  Usando curl (barra de progreso en esta terminal)...")
    status <- system2(
      curl_bin,
      c("-L", "--fail", "--retry", "3", "--progress-bar", "-o", dest, url),
      stdout = "",
      stderr = ""
    )
    ok <- identical(status, 0L) && file.exists(dest) && file.info(dest)$size > 0
    if (!ok) {
      avance("  curl fallo; reintento con download.file() de R...")
    }
  }

  if (!ok) {
    options(timeout = max(getOption("timeout"), 36000))
    utils::download.file(url, destfile = dest, mode = "wb", quiet = FALSE, cacheOK = FALSE)
    ok <- file.exists(dest) && file.info(dest)$size > 0
  }

  if (!ok) stop("No se pudo descargar: ", url)
  mb <- round(file.info(dest)$size / 1024^2, 1)
  avance(paste("  Listo:", dest, "(", mb, "MB )"))
  dest
}