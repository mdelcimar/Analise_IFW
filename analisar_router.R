#!/usr/bin/env Rscript

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- sub("^--file=", "", script_arg[[1L]])
script_path <- gsub("~+~", " ", script_path, fixed = TRUE)
script_dir <- dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE))
input_path <- file.path(script_dir, "router.csv.gz")
output_dir <- file.path(script_dir, "graficos_router")
chunk_size <- 50000L
workers <- parallel::detectCores(logical = TRUE)
if (is.na(workers) || workers < 1L) {
  warning("Não foi possível detectar CPUs; a leitura usará um processo.")
  workers <- 1L
}
columns <- c(
  "channel", "action", "protocol", "service", "input_zone", "output_zone",
  "geoip_source", "geoip_destination"
)

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0L) {
  if (identical(args, c("--help")) || identical(args, c("-h"))) {
    cat(
      "Uso: Rscript analisar_router.R [caminho/para/router.csv.gz]\n",
      "Por padrão, lê router.csv.gz na pasta do script e salva os gráficos ",
      "em graficos_router/. O processamento usa todas as CPUs lógicas ",
      "detectadas.\n",
      sep = ""
    )
    quit(status = 0L)
  }
  if (length(args) != 1L) {
    stop("Informe no máximo um caminho para o arquivo CSV compactado.")
  }
  input_path <- args[[1L]]
}

required_packages <- c(
  "readr", "dplyr", "ggplot2", "FactoMineR", "factoextra", "ggrepel"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop(
    "Instale os pacotes necessários antes de executar: ",
    paste(missing_packages, collapse = ", ")
  )
}

if (!file.exists(input_path)) {
  stop("Arquivo não encontrado: ", input_path)
}

header <- readr::read_csv(
  input_path,
  n_max = 0L,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE,
  progress = FALSE
)
missing_columns <- setdiff(columns, names(header))
if (length(missing_columns) > 0L) {
  stop(
    "Coluna(s) ausente(s) no CSV do router: ",
    paste(missing_columns, collapse = ", ")
  )
}

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
metrics <- stats::setNames(rep(list(list()), length(columns) + 1L),
                           c(columns, "geoip_flow"))
rows_read <- 0L
chunks_read <- 0L

summarize_partition <- function(data, columns) {
  add_counts <- function(column) {
    values <- trimws(as.character(data[[column]]))
    valid <- !is.na(values) & nzchar(values)
    if (!any(valid)) return(data.frame())
    data.frame(value = values[valid], stringsAsFactors = FALSE) |>
      dplyr::count(value, name = "n")
  }

  summaries <- stats::setNames(lapply(columns, add_counts), columns)
  source <- trimws(as.character(data$geoip_source))
  destination <- trimws(as.character(data$geoip_destination))
  valid <- !is.na(source) & nzchar(source) &
    !is.na(destination) & nzchar(destination)
  summaries$geoip_flow <- if (any(valid)) {
    data.frame(
      geoip_source = source[valid],
      geoip_destination = destination[valid],
      stringsAsFactors = FALSE
    ) |>
      dplyr::count(geoip_source, geoip_destination, name = "n")
  } else {
    data.frame()
  }
  summaries
}

process_chunk <- function(data, position) {
  if (nrow(data) == 0L) return(invisible(NULL))
  partition_count <- min(workers, nrow(data))
  row_groups <- split(
    seq_len(nrow(data)),
    rep_len(seq_len(partition_count), nrow(data))
  )
  partitions <- lapply(row_groups, function(rows) data[rows, , drop = FALSE])
  results <- parallel::parLapply(
    cluster,
    partitions,
    summarize_partition,
    columns = columns
  )

  for (result in results) {
    for (metric in names(result)) {
      if (nrow(result[[metric]]) > 0L) {
        metrics[[metric]][[length(metrics[[metric]]) + 1L]] <<-
          result[[metric]]
      }
    }
  }

  rows_read <<- rows_read + nrow(data)
  chunks_read <<- chunks_read + 1L
  if (chunks_read %% 20L == 0L) {
    message(
      "Registros lidos: ",
      format(
        rows_read,
        big.mark = ".",
        decimal.mark = ",",
        scientific = FALSE
      )
    )
  }
  invisible(NULL)
}

message("Lendo ", basename(input_path), " em blocos...")
message(
  "Processamento paralelo usando ",
  workers,
  " CPU(s) lógica(s)."
)
read_router_chunks <- function() {
  cluster <<- parallel::makeCluster(workers)
  on.exit(parallel::stopCluster(cluster), add = TRUE)
  invisible(readr::read_csv_chunked(
    input_path,
    callback = readr::DataFrameCallback$new(process_chunk),
    chunk_size = chunk_size,
    col_types = readr::cols(.default = readr::col_character()),
    progress = TRUE,
    show_col_types = FALSE
  ))
}
read_router_chunks()
message(
  "Leitura concluída: ",
  format(
    rows_read,
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE
  ),
  " registros em ",
  format(
    chunks_read,
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE
  ),
  " bloco(s)."
)

combine_counts <- function(column) {
  parts <- metrics[[column]]
  if (length(parts) == 0L) return(data.frame(value = character(), n = integer()))
  dplyr::bind_rows(parts) |>
    dplyr::group_by(value) |>
    dplyr::summarise(n = sum(n), .groups = "drop")
}

combine_flows <- function() {
  parts <- metrics$geoip_flow
  if (length(parts) == 0L) {
    return(data.frame(
      geoip_source = character(),
      geoip_destination = character(),
      n = integer()
    ))
  }
  dplyr::bind_rows(parts) |>
    dplyr::group_by(geoip_source, geoip_destination) |>
    dplyr::summarise(n = sum(n), .groups = "drop")
}

save_bar <- function(data, title, filename, top = Inf) {
  if (nrow(data) == 0L) {
    message("Sem dados para gerar: ", title)
    return(invisible(NULL))
  }
  data <- data |>
    dplyr::arrange(dplyr::desc(n)) |>
    dplyr::slice_head(n = top) |>
    dplyr::mutate(label = as.character(value))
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

save_geoip_flows <- function(flows) {
  flow_path <- file.path(output_dir, "router_geoip_fluxos.csv")
  readr::write_csv(flows, flow_path)
  if (nrow(flows) == 0L) {
    message("Sem pares geoip_source/geoip_destination preenchidos; gráfico não gerado.")
    return(invisible(NULL))
  }

  plotted_flows <- flows |>
    dplyr::arrange(dplyr::desc(n)) |>
    dplyr::slice_head(n = 20L) |>
    dplyr::mutate(
      label = paste(geoip_source, "->", geoip_destination)
    )
  plot <- ggplot2::ggplot(
    plotted_flows,
    ggplot2::aes(x = stats::reorder(label, n), y = n)
  ) +
    ggplot2::geom_col(fill = "#3569a8") +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = "Ligações por origem e destino GeoIP",
      x = "geoip_source -> geoip_destination",
      y = "Quantidade de ligações"
    ) +
    ggplot2::theme_minimal()
  ggplot2::ggsave(
    file.path(output_dir, "router_geoip_ligacoes.png"),
    plot = plot,
    width = 12,
    height = if (nrow(plotted_flows) > 15L) 8 else 6,
    dpi = 150,
    limitsize = FALSE
  )
  if (nrow(flows) > nrow(plotted_flows)) {
    message(
      "O gráfico mostra os 20 pares mais frequentes; a tabela CSV contém todos."
    )
  }
}

save_geoip_mca <- function(flows) {
  if (nrow(flows) < 3L) {
    message("MCA GeoIP não gerada: são necessários ao menos 3 pares distintos.")
    return(invisible(NULL))
  }

  collapse_rare_categories <- function(values, weights, max_categories = 10L) {
    counts <- data.frame(value = values, n = weights) |>
      dplyr::group_by(value) |>
      dplyr::summarise(n = sum(n), .groups = "drop") |>
      dplyr::arrange(dplyr::desc(n), value)
    if (nrow(counts) <= max_categories) return(values)

    kept_values <- counts |>
      dplyr::slice_head(n = max_categories - 1L) |>
      dplyr::pull(value)
    ifelse(
      values %in% kept_values,
      values,
      "Outros (categorias menos frequentes)"
    )
  }

  source <- collapse_rare_categories(
    flows$geoip_source,
    flows$n
  )
  destination <- collapse_rare_categories(
    flows$geoip_destination,
    flows$n
  )
  categories <- data.frame(
    geoip_source = factor(source),
    geoip_destination = factor(destination)
  )
  level_counts <- vapply(categories, nlevels, integer(1))
  constant_fields <- names(level_counts)[level_counts < 2L]
  if (length(constant_fields) > 0L) {
    message(
      "MCA GeoIP não gerada: categoria(s) sem variação: ",
      paste(constant_fields, collapse = ", "),
      "."
    )
    return(invisible(NULL))
  }

  result <- FactoMineR::MCA(
    categories,
    row.w = flows$n,
    graph = FALSE
  )

  select_frequent_categories <- function(field, values) {
    selected <- data.frame(value = values, n = flows$n) |>
      dplyr::group_by(value) |>
      dplyr::summarise(n = sum(n), .groups = "drop") |>
      dplyr::arrange(dplyr::desc(n), value)
    selected_values <- selected |>
      dplyr::slice_head(n = 5L) |>
      dplyr::pull(value)
    paste0(field, "_", selected_values)
  }
  selected_categories <- c(
    select_frequent_categories("geoip_source", source),
    select_frequent_categories("geoip_destination", destination)
  )
  coordinates <- as.data.frame(result$var$coord[, 1:2, drop = FALSE])
  coordinates$category <- rownames(coordinates)
  coordinates <- coordinates[
    coordinates$category %in% selected_categories,
    ,
    drop = FALSE
  ]
  coordinates$variable <- ifelse(
    startsWith(coordinates$category, "geoip_source_"),
    "Origem",
    "Destino"
  )
  coordinates$category <- sub(
    "^geoip_(source|destination)_",
    "",
    coordinates$category
  )
  category_plot <- ggplot2::ggplot(
    coordinates,
    ggplot2::aes(
      x = `Dim 1`,
      y = `Dim 2`,
      color = variable,
      label = category
    )
  ) +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "grey50"
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      color = "grey50"
    ) +
    ggplot2::geom_point(size = 3) +
    ggrepel::geom_text_repel(
      max.overlaps = Inf,
      box.padding = 0.5,
      point.padding = 0.5,
      force = 2,
      min.segment.length = 0,
      seed = 1,
      show.legend = FALSE
    ) +
    ggplot2::scale_color_manual(values = c(Origem = "#00bfc4", Destino = "#f8766d")) +
    ggplot2::labs(
      title = "MCA das categorias GeoIP mais frequentes",
      subtitle = "Cinco categorias por campo; categorias raras agrupadas no cálculo",
      x = paste0("Dim 1 (", round(result$eig[1L, 2L], 1L), "%)"),
      y = paste0("Dim 2 (", round(result$eig[2L, 2L], 1L), "%)"),
      color = NULL
    ) +
    ggplot2::theme_minimal()
  eigenvalue_plot <- factoextra::fviz_eig(
    result,
    addlabels = TRUE,
    title = "Variância explicada pela MCA GeoIP"
  )
  ggplot2::ggsave(
    file.path(output_dir, "router_geoip_mca_categorias.png"),
    plot = category_plot,
    width = 10,
    height = 7,
    dpi = 150
  )
  ggplot2::ggsave(
    file.path(output_dir, "router_geoip_mca_variancia.png"),
    plot = eigenvalue_plot,
    width = 10,
    height = 7,
    dpi = 150
  )
  invisible(result)
}

save_bar(
  combine_counts("channel"),
  "Eventos por tipo de channel",
  "router_channel.png"
)
save_bar(
  combine_counts("action"),
  "Ações do roteador (allow/deny)",
  "router_action.png"
)
save_bar(
  combine_counts("protocol"),
  "Protocolos utilizados",
  "router_protocol.png"
)
save_bar(
  combine_counts("service"),
  "10 serviços mais utilizados",
  "router_top_10_services.png",
  top = 10L
)
save_bar(
  combine_counts("input_zone"),
  "Registros por zona de entrada",
  "router_input_zone.png"
)
save_bar(
  combine_counts("output_zone"),
  "Registros por zona de saída",
  "router_output_zone.png"
)
geoip_flows <- combine_flows()
save_geoip_flows(geoip_flows)
save_geoip_mca(geoip_flows)

message("Gráficos e fluxos GeoIP salvos em: ", output_dir)
