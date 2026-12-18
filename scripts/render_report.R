# Generar el informe web y el PDF antes de registrar el promedio publicado.
generar_reporte <- function() {
  ruta <- "data/historico_promedios_publicados.csv"
  temporal <- tempfile("sondeo-promedio-")
  dir.create(temporal)
  valor_anterior <- Sys.getenv("SONDEO_PROMEDIO_TEMPORAL", unset = NA_character_)
  on.exit({
    if (is.na(valor_anterior)) {
      Sys.unsetenv("SONDEO_PROMEDIO_TEMPORAL")
    } else {
      Sys.setenv(SONDEO_PROMEDIO_TEMPORAL = valor_anterior)
    }
    unlink(temporal, recursive = TRUE)
  }, add = TRUE)

  ruta_web <- file.path(temporal, "web.rds")
  ruta_pdf <- file.path(temporal, "pdf.rds")

  Sys.setenv(SONDEO_PROMEDIO_TEMPORAL = ruta_web)
  quarto::quarto_render(input = "docs/index.qmd")

  Sys.setenv(SONDEO_PROMEDIO_TEMPORAL = ruta_pdf)
  quarto::quarto_render(input = "pdf-report/index.qmd")

  web <- readRDS(ruta_web)
  pdf <- readRDS(ruta_pdf)
  if (!isTRUE(all.equal(web, pdf))) {
    stop("Los promedios del reporte web y del PDF no coinciden.")
  }

  publicados <- readr::read_csv(
    ruta,
    col_types = readr::cols(
      date = readr::col_date(), buy = readr::col_double(),
      sell = readr::col_double()
    )
  )
  existente <- publicados[publicados$date == pdf$date, , drop = FALSE]
  if (nrow(existente) > 0L &&
      (nrow(existente) != 1L ||
       !isTRUE(all.equal(existente$buy, pdf$buy)) ||
       !isTRUE(all.equal(existente$sell, pdf$sell)))) {
    stop("El promedio de esta fecha ya fue publicado con otros valores.")
  }

  # No registrar nuevas tasas si no se generó correctamente el PDF.
  pdf_temporal <- file.path(temporal, "Sondeo mercado cambiario.pdf")
  pagedown::chrome_print("pdf-report/index.html", pdf_temporal)
  if (!file.exists(pdf_temporal) || file.info(pdf_temporal)$size <= 0) {
    stop("No se generó el PDF.")
  }
  if (!file.copy(pdf_temporal, "Sondeo mercado cambiario.pdf", overwrite = TRUE)) {
    stop("No se pudo actualizar el PDF final. Verificar que no este abierto.")
  }

  if (nrow(existente) == 0L) {
    publicados <- dplyr::bind_rows(publicados, pdf) |>
      dplyr::arrange(date)
    readr::write_csv(publicados, ruta)
    message("Promedio publicado guardado: ", pdf$date)
  } else {
    message("El promedio publicado ya existe y se conserva: ", pdf$date)
  }

  invisible(pdf)
}

generar_reporte()
