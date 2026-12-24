
box::use(
  stringr[str_detect],
  dplyr[filter, select, mutate, arrange, group_by, ungroup, rename, left_join],
)

#' Read and process exchange rate data
#'
#' This function loads historical exchange rate data from one of two sources 
#' ("banks" or "infodolar"), processes the data, and calculates changes and 
#' gaps relative to a benchmark lag.
#'
#' @param source Character string indicating the data source. Options are 
#' `"banks"` (default) or `"infodolar"`.
#' @param benchmark_lag Integer specifying the number of days to lag for 
#' comparison. Defaults to 1.
#'
#' @return A data frame with the following columns:
#' \describe{
#'   \item{date}{Current observation date.}
#'   \item{lag_date}{Date used for lagged values.}
#'   \item{entidad}{Name of the financial institution.}
#'   \item{buy}{Current buy rate.}
#'   \item{lag_buy}{Lagged buy rate.}
#'   \item{sell}{Current sell rate.}
#'   \item{lag_sell}{Lagged sell rate.}
#'   \item{gap}{Difference between current sell and buy rates.}
#'   \item{lag_gap}{Difference between lagged sell and buy rates.}
#'   \item{d_sell}{Change in sell rate compared to lag.}
#'   \item{d_buy}{Change in buy rate compared to lag.}
#' }
#'
#' @examples
#' \dontrun{
#'   read_tc_data("banks", benchmark_lag = 2)
#'   read_tc_data("infodolar")
#' }
#' 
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
    raw_data <- select(raw_data, date, entidad, buy = compra, sell = venta)
  } else {
    raw_data <- raw_data |> 
      dplyr::filter(
        # Remover una de las tasas de scotia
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
      d_buy = buy - lag_buy,
    ) |>
    select(date, lag_date, entidad, buy, lag_buy, sell, lag_sell, gap, lag_gap, d_sell, d_buy)
}

update_daily_tasa <- function(date, target_bank, compra, venta) {
  rds_file <- paste0("data/from_banks/rds/", date, ".rds")
  csv_file <- paste0("data/from_banks/csv/", date, ".csv")

  if (!file.exists(rds_file)) {
    stop("There is no data for the date you're trying to modify")
  }
  
  original_data <- readRDS(rds_file)

  bank_excluded <- original_data |>
    dplyr::filter(bank != target_bank)
  
  new_data <- bank_excluded |>
    dplyr::add_row(
      date = as.Date(date),
      bank = target_bank,
      buy = compra,
      sell = venta
    )
  
  readr::write_rds(new_data, rds_file)
  readr::write_csv(new_data, csv_file)

  historico_from_banks <- list.files("data/from_banks/rds", full.names = TRUE) |>
    purrr::map(readr::read_rds) |>
    purrr::list_rbind()
  
  readr::write_rds(historico_from_banks, "data/from_banks/_historico_from_banks.rds")
  readr::write_csv(historico_from_banks, "data/from_banks/_historico_from_banks.csv", na = "")
}

# ============================================================
# COMPLETAR TASAS DEL 23 DE DICIEMBRE DE 2026
# Para comparación del reporte del 24 de diciembre de 2026
# ============================================================

# Banco Lafise
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "Banco Lafise",
  compra = 59.15,
  venta = 62.35
)

# Banesco
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "Banesco",
  compra = 59.10,
  venta = 62.35
)

# Scotiabank
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "Scotiabank",
  compra = 59.00,
  venta = 62.35
)

# Banco Popular
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "Banco Popular",
  compra = 58.95,
  venta = 62.30
)

# Promerica
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "Promerica",
  compra = 59.20,
  venta = 62.25
)

# Banco Vimenca
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "Banco Vimenca",
  compra = 59.50,
  venta = 62.25
)

# Banco Caribe
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "Banco Caribe",
  compra = 59.75,
  venta = 62.25
)

# Banco Ademi
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "Banco Ademi",
  compra = 59.65,
  venta = 62.15
)

# Banco BHD
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "Banco BHD",
  compra = 58.80,
  venta = 62.15
)

# Banreservas
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "Banreservas",
  compra = 59.35,
  venta = 62.15
)

# BDI
update_daily_tasa(
  date = "2026-12-23",
  target_bank = "BDI",
  compra = 59.75,
  venta = 61.85
)

# ============================================================
# VERIFICAR TASAS REGISTRADAS EN EL HISTÓRICO
# ============================================================

historico <- readRDS(
  "data/from_banks/_historico_from_banks.rds"
)

historico |>
  dplyr::filter(
    date == as.Date("2026-12-23"),
    bank %in% c(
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
    )
  ) |>
  dplyr::select(date, bank, buy, sell) |>
  dplyr::arrange(bank) |>
  print(n = Inf)
