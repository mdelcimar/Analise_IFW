#!/usr/bin/env Rscript

required_packages <- c("readr", "dplyr", "ggplot2")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop(
    "Instale os pacotes necessários antes de executar: ",
    paste(missing_packages, collapse = ", ")
  )
}

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_arg[[1L]])
script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
script_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))
input_path <- file.path(script_dir, "ldap.csv.gz")
output_dir <- file.path(script_dir, "graficos_ldap")
chunk_size <- 50000L

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0L) {
  if (identical(args, c("--help")) || identical(args, c("-h"))) {
    cat(
      "Uso: Rscript analisar_ldap.R [caminho/para/ldap.csv.gz]\n",
      "Por padrão, lê ldap.csv.gz na pasta do script e salva os gráficos ",
      "em graficos_ldap/.\n",
      sep = ""
    )
    quit(status = 0L)
  }
  if (length(args) != 1L) {
    stop("Informe no máximo um caminho para o arquivo CSV compactado.")
  }
  input_path <- args[[1L]]
}

if (!file.exists(input_path)) {
  stop("Arquivo não encontrado: ", input_path)
}
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

metrics <- list(host = list(), operation = list(), host_operation = list())
rows_read <- 0L

add_counts <- function(data, columns) {
  if (!all(columns %in% names(data))) {
    stop("Coluna(s) ausente(s) no CSV LDAP: ", paste(columns, collapse = ", "))
  }
  valid <- data |>
    dplyr::filter(dplyr::if_all(
      dplyr::all_of(columns),
      ~ !is.na(.x) & nzchar(trimws(as.character(.x)))
    ))
  if (nrow(valid) == 0L) return(data.frame())
  valid |>
    dplyr::group_by(dplyr::across(dplyr::all_of(columns))) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop")
}

process_chunk <- function(data, position) {
  rows_read <<- rows_read + nrow(data)
  required_columns <- c("host", "operation")
  if (!all(required_columns %in% names(data))) {
    stop(
      "O CSV LDAP precisa conter as colunas: ",
      paste(required_columns, collapse = ", ")
    )
  }

  data$host <- trimws(data$host)
  data$operation <- trimws(data$operation)
  data$host[data$host == "ns1"] <- "ldap1"
  data$host[data$host == "ns2"] <- "ldap2"

  metrics$host[[length(metrics$host) + 1L]] <<- add_counts(data, "host")
  metrics$operation[[length(metrics$operation) + 1L]] <<-
    add_counts(data, "operation")
  metrics$host_operation[[length(metrics$host_operation) + 1L]] <<-
    add_counts(data, c("host", "operation"))

  if (position %% (chunk_size * 20L) == 0L) {
    message(
      "Registros lidos: ",
      format(rows_read, big.mark = ".", scientific = FALSE)
    )
  }
}

message("Lendo ", basename(input_path), " em blocos...")
invisible(readr::read_csv_chunked(
  input_path,
  callback = readr::DataFrameCallback$new(process_chunk),
  chunk_size = chunk_size,
  col_types = readr::cols(.default = readr::col_character()),
  progress = TRUE,
  show_col_types = FALSE
))
message(
  "Leitura concluída: ",
  format(
    rows_read,
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE
  ),
  " registros."
)

combine_counts <- function(metric) {
  parts <- metrics[[metric]]
  if (length(parts) == 0L) return(data.frame())
  dplyr::bind_rows(parts) |>
    dplyr::group_by(dplyr::across(-n)) |>
    dplyr::summarise(n = sum(n), .groups = "drop")
}

save_bar <- function(data, key, title, filename) {
  if (nrow(data) == 0L) {
    message("Sem dados para gerar: ", title)
    return(invisible(NULL))
  }
  data$label <- as.character(data[[key]])
  data <- data |>
    dplyr::arrange(dplyr::desc(n))
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = stats::reorder(label, n), y = n)
  ) +
    ggplot2::geom_col(fill = "#3569a8") +
    ggplot2::coord_flip() +
    ggplot2::labs(title = title, x = NULL, y = "Registros") +
    ggplot2::theme_minimal()
  height <- if (nrow(data) > 15L) max(8, nrow(data) * 0.38) else 6
  ggplot2::ggsave(
    file.path(output_dir, filename),
    plot = plot,
    width = 10,
    height = height,
    dpi = 150,
    limitsize = FALSE
  )
}

save_grouped_bar <- function(data) {
  if (nrow(data) == 0L) {
    message("Sem dados para gerar: Operações LDAP por servidor")
    return(invisible(NULL))
  }
  operation_order <- data |>
    dplyr::group_by(operation) |>
    dplyr::summarise(total = sum(n), .groups = "drop") |>
    dplyr::arrange(total) |>
    dplyr::pull(operation)
  data$operation <- factor(data$operation, levels = operation_order)
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = operation, y = n, fill = host)
  ) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = "Operações LDAP por servidor",
      x = NULL,
      y = "Registros",
      fill = "Servidor"
    ) +
    ggplot2::theme_minimal()
  height <- if (length(operation_order) > 15L) {
    max(8, length(operation_order) * 0.38)
  } else {
    6
  }
  ggplot2::ggsave(
    file.path(output_dir, "ldap_operacoes_por_servidor.png"),
    plot = plot,
    width = 10,
    height = height,
    dpi = 150,
    limitsize = FALSE
  )
}

save_bar(
  combine_counts("host"),
  "host",
  "Acessos LDAP por servidor",
  "ldap_acessos_por_servidor.png"
)
save_bar(
  combine_counts("operation"),
  "operation",
  "Operações realizadas na base LDAP",
  "ldap_operacoes.png"
)
save_grouped_bar(combine_counts("host_operation"))

message("Gráficos salvos em: ", output_dir)
