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
if (length(script_arg) == 0L) {
  stop("Não foi possível determinar o caminho deste script.")
}
script_path <- sub("^--file=", "", script_arg[[1L]])
script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
script_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))
input_path <- file.path(script_dir, "sql.csv.gz")
output_dir <- file.path(script_dir, "graficos_sql")
chunk_size <- 50000L

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0L) {
  if (identical(args, c("--help")) || identical(args, c("-h"))) {
    cat(
      "Uso: Rscript analisar_sql.R [caminho/para/sql.csv.gz]\n",
      "Por padrão, lê sql.csv.gz na pasta do script e salva três gráficos ",
      "em graficos_sql/.\n",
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

header <- readr::read_csv(
  input_path,
  n_max = 0L,
  col_types = readr::cols(.default = readr::col_character()),
  progress = FALSE,
  show_col_types = FALSE
)
available_columns <- names(header)
query_column <- if ("Query" %in% available_columns) {
  "Query"
} else if ("command" %in% available_columns) {
  "command"
} else if ("query_type" %in% available_columns) {
  "query_type"
} else {
  NA_character_
}
if (is.na(query_column)) {
  stop("O CSV SQL precisa conter a coluna Query, command ou query_type.")
}
required_columns <- c("event_type", "user", query_column)
missing_columns <- setdiff(required_columns, available_columns)
if (length(missing_columns) > 0L) {
  stop(
    "Coluna(s) ausente(s) no CSV SQL: ",
    paste(missing_columns, collapse = ", ")
  )
}
if (query_column != "Query") {
  message("Coluna Query não encontrada; usando a coluna ", query_column, ".")
}

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
metrics <- list(event_type = list(), query = list(), user = list())
rows_read <- 0L
available_cores <- parallel::detectCores(logical = TRUE)
if (is.na(available_cores) || available_cores < 1L) {
  available_cores <- 1L
}
workers <- as.integer(available_cores)

process_partition <- function(data, query_column) {
  count_column <- function(column) {
    values <- trimws(as.character(data[[column]]))
    valid <- !is.na(values) & nzchar(values)
    if (!any(valid)) {
      return(data.frame(value = character(), n = integer()))
    }
    dplyr::count(
      data.frame(value = values[valid], stringsAsFactors = FALSE),
      value,
      name = "n"
    )
  }

  list(
    event_type = count_column("event_type"),
    query = count_column(query_column),
    user = count_column("user")
  )
}

read_log <- function() {
  cluster <- if (workers > 1L) parallel::makeCluster(workers) else NULL
  if (!is.null(cluster)) {
    on.exit(parallel::stopCluster(cluster), add = TRUE)
  }

  process_chunk <- function(data, position) {
    rows_read <<- rows_read + nrow(data)
    if (nrow(data) > 0L) {
      partition_count <- min(workers, nrow(data))
      row_groups <- split(
        seq_len(nrow(data)),
        rep_len(seq_len(partition_count), nrow(data))
      )
      partitions <- lapply(
        row_groups,
        function(rows) data[rows, , drop = FALSE]
      )
      results <- if (is.null(cluster)) {
        lapply(partitions, process_partition, query_column = query_column)
      } else {
        parallel::parLapply(
          cluster,
          partitions,
          process_partition,
          query_column = query_column
        )
      }

      for (result in results) {
        for (metric in names(metrics)) {
          part <- result[[metric]]
          if (nrow(part) > 0L) {
            metrics[[metric]][[length(metrics[[metric]]) + 1L]] <<- part
          }
        }
      }
    }

    if (position %% (chunk_size * 20L) == 0L) {
      message(
        "Registros lidos: ",
        format(rows_read, big.mark = ".", scientific = FALSE)
      )
    }
  }

  invisible(readr::read_csv_chunked(
    input_path,
    callback = readr::DataFrameCallback$new(process_chunk),
    chunk_size = chunk_size,
    col_types = readr::cols(.default = readr::col_character()),
    progress = TRUE,
    show_col_types = FALSE
  ))
}

message(
  "Lendo ", basename(input_path), " em blocos usando ",
  workers, " núcleo(s) lógico(s)..."
)
read_log()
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
  if (length(parts) == 0L) {
    return(data.frame(value = character(), n = integer()))
  }
  dplyr::bind_rows(parts) |>
    dplyr::group_by(value) |>
    dplyr::summarise(n = sum(n), .groups = "drop")
}

save_bar <- function(data, title, filename) {
  if (nrow(data) == 0L) {
    message("Sem dados para gerar: ", title)
    return(invisible(NULL))
  }
  data <- data |>
    dplyr::arrange(dplyr::desc(n))
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = stats::reorder(value, n), y = n)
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

save_bar(
  combine_counts("event_type"),
  "Eventos SQL por tipo (event_type)",
  "sql_eventos_por_tipo.png"
)
save_bar(
  combine_counts("query"),
  paste("Tipos de query SQL (", query_column, ")", sep = ""),
  "sql_tipos_query.png"
)
save_bar(
  combine_counts("user"),
  "Eventos SQL por usuário",
  "sql_eventos_por_usuario.png"
)

message("Gráficos salvos em: ", output_dir)
