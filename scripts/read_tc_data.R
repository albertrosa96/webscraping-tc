
box::use(
  stringr[str_detect],
  dplyr[filter, select, mutate, arrange, group_by, ungroup, rename, left_join],
)

#' Read and process exchange rate data
#' @export
read_tc_data <- function(source = c("banks", "infodolar"), benchmark_lag = 1) {
  source <- match.arg(source)

  file_path <- switch(
    source,
    banks = "data/from_banks/_historico_from_banks.rds",
    infodolar = "data/infodolar/_historico_infodolar.rds"
  )

  raw_data <- readRDS(here::here(file_path))

  if (source == "infodolar") {
    raw_data <- select(
      raw_data, date, entidad,
      buy = compra, sell = venta
    )
  } else {
    raw_data <- raw_data |>
      dplyr::filter(
        is.na(tipo) |
        str_detect(tipo, "Digitales")
      ) |>
      select(-tipo) |>
      rename(entidad = bank)
  }

  current_data <- raw_data |>
    arrange(date)

  lagged_data <- current_data |>
    mutate(
      lag_date = date,
      date = date + benchmark_lag
    ) |>
    rename(lag_buy = buy, lag_sell = sell)

  current_data |>
    left_join(lagged_data, by = c("date", "entidad")) |>
    mutate(
      gap = sell - buy,
      lag_gap = lag_sell - lag_buy,
      d_sell = sell - lag_sell,
      d_buy = buy - lag_buy
    ) |>
    select(
      date, lag_date, entidad,
      buy, lag_buy, sell, lag_sell,
      gap, lag_gap, d_sell, d_buy
    )
}

# Actualizacion manual de tasas

update_daily_tasa <- function(date, target_bank, compra, venta) {

  rds_file <- here::here(
    "data", "from_banks", "rds",
    paste0(date, ".rds")
  )

  csv_file <- here::here(
    "data", "from_banks", "csv",
    paste0(date, ".csv")
  )

  if (!file.exists(rds_file)) {
    stop("No existe el archivo: ", rds_file)
  }

  original_data <- readRDS(rds_file)

  new_data <- original_data |>
    dplyr::filter(bank != target_bank) |>
    dplyr::add_row(
      date = as.Date(date),
      bank = target_bank,
      buy = compra,
      sell = venta
    )

  readr::write_rds(new_data, rds_file)
  readr::write_csv(new_data, csv_file)

  historico_from_banks <- list.files(
    here::here("data", "from_banks", "rds"),
    pattern = "\\.rds$",
    full.names = TRUE
  ) |>
    purrr::map(readr::read_rds) |>
    purrr::list_rbind()

  readr::write_rds(
    historico_from_banks,
    here::here("data/from_banks/_historico_from_banks.rds")
  )

  readr::write_csv(
    historico_from_banks,
    here::here("data/from_banks/_historico_from_banks.csv"),
    na = ""
  )
}

# ============================================================
# CORRECCION DE TASAS DEL 23 DE DICIEMBRE DE 2026
# ============================================================

corregir_tasas_23 <- function() {

  fecha <- "2026-12-23"

  rds_file <- here::here(
    "data", "from_banks", "rds",
    paste0(fecha, ".rds")
  )

  csv_file <- here::here(
    "data", "from_banks", "csv",
    paste0(fecha, ".csv")
  )

  if (!file.exists(rds_file)) {
    stop("No existe el archivo historico del 23 de diciembre: ", rds_file)
  }

  correcciones <- tibble::tibble(
    date = as.Date(fecha),
    bank = c(
      "Banco Lafise",
      "Banesco",
      "Scotiabank",
      "Banco Popular",
      "Promerica",
      "Banco Vimenca",
      "Banco Caribe",
      "Banco Ademi",
      "Banco BHD",
      "Banreservas",
      "BDI"
    ),
    buy = c(
      59.15,
      59.10,
      59.00,
      58.95,
      59.20,
      59.50,
      59.75,
      59.65,
      58.80,
      59.35,
      59.75
    ),
    sell = c(
      62.35,
      62.35,
      62.35,
      62.30,
      62.25,
      62.25,
      62.25,
      62.15,
      62.15,
      62.15,
      61.85
    )
  )

  original_data <- readRDS(rds_file)

  new_data <- original_data |>
    dplyr::filter(!bank %in% correcciones$bank) |>
    dplyr::bind_rows(correcciones) |>
    dplyr::arrange(date, bank)

  readr::write_rds(new_data, rds_file)
  readr::write_csv(new_data, csv_file, na = "")

  historico <- list.files(
    here::here("data", "from_banks", "rds"),
    pattern = "\\.rds$",
    full.names = TRUE
  ) |>
    purrr::map(readr::read_rds) |>
    purrr::list_rbind() |>
    dplyr::arrange(date, bank)

  readr::write_rds(
    historico,
    here::here("data/from_banks/_historico_from_banks.rds")
  )

  readr::write_csv(
    historico,
    here::here("data/from_banks/_historico_from_banks.csv"),
    na = ""
  )

  message("Tasas del 23 de diciembre actualizadas.")

  historico |>
    dplyr::filter(
      date == as.Date(fecha),
      bank %in% correcciones$bank
    ) |>
    dplyr::select(date, bank, buy, sell) |>
    dplyr::arrange(bank) |>
    print(n = Inf)
}

# corregir_tasas_23()
