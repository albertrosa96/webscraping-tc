# Generar el informe web y el PDF antes de registrar el promedio publicado.
generar_reporte <- function() {
  ruta <- "data/historico_promedios_publicados.csv"

  forzar <- identical(
    tolower(Sys.getenv("FORZAR_ACTUALIZACION", "false")),
    "true"
  )

  fecha_hoy <- as.Date(
    format(Sys.time(), "%Y-%m-%d", tz = "America/Santo_Domingo")
  )

  temporal <- tempfile("sondeo-promedio-")
  dir.create(temporal)

  valor_anterior <- Sys.getenv(
    "SONDEO_PROMEDIO_TEMPORAL",
    unset = NA_character_
  )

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

  if (nrow(pdf) != 1L ||
      is.na(pdf$date) ||
      !is.finite(pdf$buy) ||
      !is.finite(pdf$sell)) {
    stop("Los datos del promedio generado no son validos.")
  }

  if (forzar && as.Date(pdf$date) != fecha_hoy) {
    stop("Solo se permite forzar la actualizacion del dia actual.")
  }

  publicados <- readr::read_csv(
    ruta,
    col_types = readr::cols(
      date = readr::col_date(),
      buy = readr::col_double(),
      sell = readr::col_double()
    )
  )

  existente <- publicados[
    publicados$date == pdf$date, , drop = FALSE
  ]

  if (nrow(existente) > 1L) {
    stop("Existen registros duplicados para esta fecha.")
  }

  cambio <- nrow(existente) == 1L &&
    (
      !isTRUE(all.equal(existente$buy, pdf$buy)) ||
      !isTRUE(all.equal(existente$sell, pdf$sell))
    )

  if (cambio && !forzar) {
    stop("El promedio de esta fecha ya fue publicado con otros valores.")
  }

  # Generar y verificar el PDF.
  pdf_temporal <- file.path(
    temporal,
    "Sondeo mercado cambiario.pdf"
  )

  pagedown::chrome_print(
    "pdf-report/index.html",
    pdf_temporal
  )

  if (!file.exists(pdf_temporal) ||
      file.info(pdf_temporal)$size <= 0) {
    stop("No se genero el PDF.")
  }

  if (!file.copy(
    pdf_temporal,
    "Sondeo mercado cambiario.pdf",
    overwrite = TRUE
  )) {
    stop("No se pudo actualizar el PDF final.")
  }

  # Registrar o actualizar el promedio sin duplicar fechas.
  if (nrow(existente) == 0L || (cambio && forzar)) {

    publicados <- publicados[
      publicados$date != pdf$date, , drop = FALSE
    ]

    publicados <- dplyr::bind_rows(publicados, pdf) |>
      dplyr::arrange(date)

    readr::write_csv(publicados, ruta)

    if (cambio && forzar) {
      message("Promedio corregido: ", pdf$date)
    } else {
      message("Promedio publicado guardado: ", pdf$date)
    }

  } else {
    message(
      "El promedio publicado ya existe y se conserva: ",
      pdf$date
    )
  }

  invisible(pdf)
}

generar_reporte()
