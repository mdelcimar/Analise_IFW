#!/usr/bin/env Rscript

Sys.setenv(TZ = "UTC")

required_packages <- c("readr", "dplyr", "ggplot2", "lubridate")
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
output_dir <- file.path(script_dir, "graficos_dns")
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

chunk_size <- 50000L
multivariate_sample_limit <- 5000L
input_files <- "dns"

available_cores <- parallel::detectCores(logical = TRUE)
if (is.na(available_cores) || available_cores < 1L) available_cores <- 1L
default_workers <- available_cores

parse_arguments <- function(args) {
  selected_file <- NULL
  workers <- default_workers
  max_rows <- NULL
  seen_file <- FALSE
  seen_workers <- FALSE
  seen_max_rows <- FALSE
  i <- 1L

  while (i <= length(args)) {
    arg <- args[[i]]
    if (arg %in% c("--help", "-h")) {
      cat(
        "Uso: Rscript analisar_dns.R [--arquivo dns] [--workers N] ",
        "[--max-linhas N]\n",
        "Workers padrão: ",
        default_workers, ".\n",
        "MCA/PCA usam até as primeiras ",
        multivariate_sample_limit,
        " linhas lidas; --max-linhas limita toda a análise.\n",
        sep = ""
      )
      quit(status = 0L)
    }

    if (arg == "--arquivo") {
      if (seen_file || i == length(args)) {
        stop("Use --arquivo uma vez, seguido de um nome de arquivo.")
      }
      seen_file <- TRUE
      i <- i + 1L
      selected_file <- args[[i]]
      selected_file <- basename(selected_file)
      selected_file <- sub("\\.csv\\.gz$", "", selected_file, ignore.case = TRUE)
      selected_file <- tolower(selected_file)
      if (!selected_file %in% input_files) {
        stop(
          "Arquivo inválido. Escolha um: ",
          paste0(input_files, ".csv.gz", collapse = ", ")
        )
      }
    } else if (arg == "--workers") {
      if (seen_workers || i == length(args)) {
        stop("--workers deve ser informado uma vez, seguido de um inteiro positivo.")
      }
      seen_workers <- TRUE
      i <- i + 1L
      workers <- suppressWarnings(as.integer(args[[i]]))
      if (is.na(workers) || workers < 1L) {
        stop("--workers deve ser um inteiro positivo.")
      }
      if (workers > available_cores) {
        stop("--workers não pode exceder os ", available_cores, " processadores lógicos disponíveis.")
      }
    } else if (arg == "--max-linhas") {
      if (seen_max_rows || i == length(args)) {
        stop("--max-linhas deve ser informado uma vez, seguido de um inteiro positivo.")
      }
      seen_max_rows <- TRUE
      i <- i + 1L
      max_rows <- suppressWarnings(as.integer(args[[i]]))
      if (is.na(max_rows) || max_rows < 1L) {
        stop("--max-linhas deve ser um inteiro positivo.")
      }
    } else {
      stop("Argumento desconhecido: ", arg, ". Use --help para ver as opções.")
    }
    i <- i + 1L
  }

  list(file = selected_file, workers = workers, max_rows = max_rows)
}

options <- parse_arguments(commandArgs(trailingOnly = TRUE))
files_to_process <- if (is.null(options$file)) input_files else options$file
workers <- options$workers
max_rows <- options$max_rows

missing_files <- files_to_process[
  !file.exists(file.path(script_dir, paste0(files_to_process, ".csv.gz")))
]
if (length(missing_files) > 0L) {
  stop(
    "Não encontrei estes arquivos .csv.gz na pasta do script: ",
    paste0(missing_files, ".csv.gz", collapse = ", ")
  )
}

new_summary <- function() {
  state <- new.env(parent = emptyenv())
  state$parts <- list()
  state$rows_read <- 0L
  state$chunks_read <- 0L
  state$multivariate_sample <- data.frame()
  state
}

add_count <- function(state, data, metric, keys) {
  if (!all(keys %in% names(data))) return(invisible(NULL))
  valid <- data |>
    dplyr::filter(dplyr::if_all(
      dplyr::all_of(keys),
      ~ !is.na(.x) & nzchar(trimws(as.character(.x)))
    ))
  if (nrow(valid) == 0L) return(invisible(NULL))

  if (requireNamespace("data.table", quietly = TRUE)) {
    summary <- data.table::as.data.table(valid)[, .(n = .N), by = keys]
    summary <- as.data.frame(summary)
  } else {
    summary <- valid |>
      dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
      dplyr::summarise(n = dplyr::n(), .groups = "drop")
  }
  state$parts[[metric]] <- c(state$parts[[metric]], list(summary))
  invisible(NULL)
}

process_chunk <- function(data, state) {
  if ("timestamp" %in% names(data)) {
    parsed_time <- lubridate::ymd_hms(data$timestamp, quiet = TRUE)
    data$hour <- lubridate::floor_date(parsed_time, unit = "hour")
  }

  add_count(state, data, "time_view", c("hour", "view"))
  add_count(state, data, "query_type_view", c("query_type", "view"))
  add_count(state, data, "host_view", c("dns_host", "view"))
  add_count(state, data, "client_view", c("client_ip", "view"))
  add_count(state, data, "domain_view", c("domain", "view"))
  add_count(state, data, "flags", "flags")
  add_count(state, data, "client_hour", c("hour", "client_ip", "view"))
}

process_partition <- function(data) {
  state <- new_summary()
  process_chunk(data, state)
  state$parts
}

process_parallel_chunk <- function(data, state, cluster) {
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
    process_partition
  )

  for (result in results) {
    for (metric in names(result)) {
      state$parts[[metric]] <- c(state$parts[[metric]], result[[metric]])
    }
  }
  invisible(NULL)
}

combine_metric <- function(state, metric, keys, value = "n") {
  parts <- state$parts[[metric]]
  if (is.null(parts) || length(parts) == 0L) return(data.frame())
  if (requireNamespace("data.table", quietly = TRUE)) {
    combined <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
    result <- combined[
      ,
      .(n = sum(get(value), na.rm = TRUE)),
      by = keys
    ]
    return(as.data.frame(result))
  }
  combined <- dplyr::bind_rows(parts)
  combined |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::summarise(
      total = sum(.data[[value]], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::rename(n = total)
}

compact_metric <- function(state, metric, keys) {
  parts <- state$parts[[metric]]
  if (!is.null(parts) && length(parts) > 1L) {
    state$parts[[metric]] <- list(combine_metric(state, metric, keys))
  }
  invisible(NULL)
}

save_bar <- function(data, key, title, filename, top = 20L) {
  if (nrow(data) == 0L || !key %in% names(data)) {
    message("Sem dados para: ", title)
    return(invisible(NULL))
  }
  data <- data |>
    dplyr::arrange(dplyr::desc(n)) |>
    dplyr::slice_head(n = top)
  data$label <- as.character(data[[key]])

  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = stats::reorder(label, n), y = n)
  ) +
    ggplot2::geom_col(fill = "#3569a8") +
    ggplot2::coord_flip() +
    ggplot2::labs(title = title, x = NULL, y = "Registros") +
    ggplot2::theme_minimal()
  ggplot2::ggsave(
    file.path(output_dir, filename),
    plot = plot,
    width = 10,
    height = 6,
    dpi = 150
  )
}

save_grouped_bar <- function(
  data, key, fill, title, filename, top = 15L, position = "stack"
) {
  if (nrow(data) == 0L || !all(c(key, fill) %in% names(data))) {
    message("Sem dados para: ", title)
    return(invisible(NULL))
  }
  top_values <- data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(key))) |>
    dplyr::summarise(total = sum(n), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(total)) |>
    dplyr::slice_head(n = top)
  data <- data |>
    dplyr::filter(.data[[key]] %in% top_values[[key]])
  data$label <- as.character(data[[key]])

  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = stats::reorder(label, n),
      y = n,
      fill = .data[[fill]]
    )
  ) +
    ggplot2::geom_col(position = position) +
    ggplot2::coord_flip() +
    ggplot2::labs(title = title, x = NULL, y = "Registros", fill = fill) +
    ggplot2::theme_minimal()
  ggplot2::ggsave(
    file.path(output_dir, filename),
    plot = plot,
    width = 10,
    height = 6,
    dpi = 150
  )
}

save_time_plot <- function(data, group, title, filename) {
  if (nrow(data) == 0L || !"hour" %in% names(data)) {
    message("Sem dados para: ", title)
    return(invisible(NULL))
  }
  data$series <- if (is.null(group)) "Total" else as.character(data[[group]])
  line_data <- data |>
    dplyr::group_by(series) |>
    dplyr::filter(dplyr::n() > 1L) |>
    dplyr::ungroup()
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = hour, y = n, color = series, group = series)
  ) +
    ggplot2::geom_line(data = line_data, linewidth = 0.7) +
    ggplot2::geom_point(size = 1.2) +
    ggplot2::labs(title = title, x = "Horário", y = "Registros", color = NULL) +
    ggplot2::theme_minimal()
  ggplot2::ggsave(
    file.path(output_dir, filename),
    plot = plot,
    width = 10,
    height = 6,
    dpi = 150
  )
}

save_mca_plots <- function(sample_data) {
  fields <- intersect(
    c("dns_host", "view", "query_type", "flags"),
    names(sample_data)
  )
  if (length(fields) < 2L || nrow(sample_data) < 3L) {
    message("MCA não gerada: são necessárias duas categorias variáveis e três registros.")
    return(invisible(NULL))
  }

  categories <- lapply(fields, function(field) {
    values <- trimws(as.character(sample_data[[field]]))
    values[is.na(values) | !nzchar(values)] <- "(ausente)"
    frequencies <- sort(table(values), decreasing = TRUE)
    if (length(frequencies) > 20L) {
      retained <- names(frequencies)[seq_len(20L)]
      values[!values %in% retained] <- "(outros)"
    }
    factor(values)
  })
  names(categories) <- fields
  categories <- as.data.frame(categories, check.names = FALSE)
  variable_counts <- vapply(
    categories, function(values) nlevels(droplevels(values)), integer(1)
  )
  categories <- categories[variable_counts >= 2L]
  if (ncol(categories) < 2L) {
    message("MCA não gerada: menos de duas variáveis categóricas têm variação.")
    return(invisible(NULL))
  }

  indicator_parts <- lapply(names(categories), function(field) {
    values <- categories[[field]]
    levels_for_field <- levels(values)
    indicator <- vapply(
      levels_for_field,
      function(level) as.numeric(values == level),
      numeric(nrow(categories))
    )
    if (is.null(dim(indicator))) {
      indicator <- matrix(indicator, ncol = 1L)
    }
    colnames(indicator) <- paste(field, levels_for_field, sep = ": ")
    indicator
  })
  indicator <- do.call(cbind, indicator_parts)
  row_mass <- rep(1 / nrow(indicator), nrow(indicator))
  column_mass <- colSums(indicator) / sum(indicator)
  expected <- outer(row_mass, column_mass)
  standardized <- (indicator / sum(indicator) - expected) / sqrt(expected)
  decomposition <- svd(standardized, nu = 2L, nv = 2L)
  if (length(decomposition$d) < 2L || sum(decomposition$d > 1e-10) < 2L) {
    message("MCA não gerada: a amostra não possui duas dimensões independentes.")
    return(invisible(NULL))
  }

  inertia <- decomposition$d^2
  dimension_percent <- 100 * inertia / sum(inertia)
  row_coordinates <- sweep(
    decomposition$u[, 1:2, drop = FALSE],
    2L,
    decomposition$d[1:2],
    `*`
  ) / sqrt(row_mass[1L])
  category_coordinates <- sweep(
    decomposition$v[, 1:2, drop = FALSE],
    2L,
    decomposition$d[1:2],
    `*`
  ) / sqrt(column_mass)
  row_plot_data <- data.frame(
    dimension_1 = row_coordinates[, 1L],
    dimension_2 = row_coordinates[, 2L],
    view = if ("view" %in% names(categories)) {
      categories$view
    } else {
      factor("registros")
    }
  )
  category_plot_data <- data.frame(
    dimension_1 = category_coordinates[, 1L],
    dimension_2 = category_coordinates[, 2L],
    category = colnames(indicator),
    variable = sub(":.*$", "", colnames(indicator))
  )
  x_label <- sprintf("Dimensão 1 (%.1f%% da inércia)", dimension_percent[1L])
  y_label <- sprintf("Dimensão 2 (%.1f%% da inércia)", dimension_percent[2L])

  individual_plot <- ggplot2::ggplot(
    row_plot_data,
    ggplot2::aes(x = dimension_1, y = dimension_2, color = view)
  ) +
    ggplot2::geom_point(alpha = 0.65, size = 1.5) +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = "MCA: consultas DNS por categorias",
      subtitle = paste(nrow(sample_data), "registros da amostra"),
      x = x_label,
      y = y_label,
      color = "View"
    ) +
    ggplot2::theme_minimal()
  ggplot2::ggsave(
    file.path(output_dir, "dns_mca_individuos.png"),
    plot = individual_plot,
    width = 10,
    height = 7,
    dpi = 150
  )

  category_plot <- ggplot2::ggplot(
    category_plot_data,
    ggplot2::aes(x = dimension_1, y = dimension_2, color = variable)
  ) +
    ggplot2::geom_hline(yintercept = 0, color = "grey85") +
    ggplot2::geom_vline(xintercept = 0, color = "grey85") +
    ggplot2::geom_point(size = 2) +
    ggplot2::geom_text(
      ggplot2::aes(label = category),
      check_overlap = TRUE,
      hjust = 0,
      nudge_x = 0.02
    ) +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = "MCA: associação entre categorias DNS",
      subtitle = "Categorias próximas tendem a ocorrer juntas",
      x = x_label,
      y = y_label,
      color = "Variável"
    ) +
    ggplot2::theme_minimal()
  ggplot2::ggsave(
    file.path(output_dir, "dns_mca_categorias.png"),
    plot = category_plot,
    width = 11,
    height = 8,
    dpi = 150
  )
  invisible(NULL)
}

save_pca_plot <- function(sample_data) {
  if (!"client_ip" %in% names(sample_data)) {
    message("PCA não gerada: a amostra não contém a coluna client_ip.")
    return(invisible(NULL))
  }
  client_ip <- trimws(as.character(sample_data$client_ip))
  valid_rows <- !is.na(client_ip) & nzchar(client_ip)
  data <- sample_data[valid_rows, , drop = FALSE]
  client_ip <- client_ip[valid_rows]
  clients <- unique(client_ip)
  if (length(clients) < 3L) {
    message("PCA não gerada: são necessários pelo menos três IPs na amostra.")
    return(invisible(NULL))
  }

  query_counts <- as.numeric(table(factor(client_ip, levels = clients)))
  distinct_domains <- rep(0, length(clients))
  if ("domain" %in% names(data)) {
    domains <- trimws(as.character(data$domain))
    valid_domains <- !is.na(domains) & nzchar(domains)
    domain_pairs <- unique(data.frame(
      client_ip = client_ip[valid_domains],
      domain = domains[valid_domains],
      stringsAsFactors = FALSE
    ))
    distinct_domains <- as.numeric(
      table(factor(domain_pairs$client_ip, levels = clients))
    )
  }
  metrics <- data.frame(
    client_ip = clients,
    consultas = log1p(query_counts),
    dominios_distintos = log1p(distinct_domains),
    stringsAsFactors = FALSE
  )

  if ("query_type" %in% names(data)) {
    query_type <- trimws(as.character(data$query_type))
    query_type[is.na(query_type) | !nzchar(query_type)] <- "(ausente)"
    valid_type <- !query_type %in% c("internal", "external")
    type_frequency <- sort(table(query_type[valid_type]), decreasing = TRUE)
    if (length(type_frequency) > 0L) {
      top_types <- names(type_frequency)[seq_len(min(5L, length(type_frequency)))]
      grouped_types <- ifelse(query_type %in% top_types, query_type, "(outros)")
      type_levels <- unique(grouped_types)
      type_counts <- table(
        factor(client_ip, levels = clients),
        factor(grouped_types, levels = type_levels)
      )
      type_count_matrix <- unclass(type_counts)
      type_proportions <- sweep(
        type_count_matrix,
        1L,
        pmax(rowSums(type_count_matrix), 1),
        `/`
      )
      colnames(type_proportions) <- make.names(
        paste0("proporcao_", colnames(type_proportions)),
        unique = TRUE
      )
      metrics <- cbind(metrics, type_proportions)
    }
  }

  numeric_metrics <- metrics[, setdiff(names(metrics), "client_ip"), drop = FALSE]
  variable_metrics <- vapply(
    numeric_metrics,
    function(values) is.finite(stats::sd(values)) && stats::sd(values) > 0,
    logical(1)
  )
  numeric_metrics <- numeric_metrics[, variable_metrics, drop = FALSE]
  if (ncol(numeric_metrics) < 2L) {
    message("PCA não gerada: são necessárias duas métricas numéricas variáveis.")
    return(invisible(NULL))
  }

  pca <- stats::prcomp(numeric_metrics, center = TRUE, scale. = TRUE)
  if (length(pca$sdev) < 2L || sum(pca$sdev > 1e-10) < 2L) {
    message("PCA não gerada: as métricas não formam duas dimensões independentes.")
    return(invisible(NULL))
  }
  explained <- 100 * pca$sdev^2 / sum(pca$sdev^2)
  view_group <- rep("(ausente)", length(clients))
  if ("view" %in% names(data)) {
    view_values <- trimws(as.character(data$view))
    view_values[is.na(view_values) | !nzchar(view_values)] <- "(ausente)"
    view_summary <- data.frame(client_ip = client_ip, view = view_values) |>
      dplyr::group_by(client_ip) |>
      dplyr::summarise(
        view = if (dplyr::n_distinct(view) > 1L) "(mista)" else dplyr::first(view),
        .groups = "drop"
      )
    view_group <- view_summary$view[match(clients, view_summary$client_ip)]
  }

  score_data <- data.frame(
    client_ip = clients,
    component_1 = pca$x[, 1L],
    component_2 = pca$x[, 2L],
    consultas = query_counts,
    view = factor(view_group),
    stringsAsFactors = FALSE
  )
  loading_data <- data.frame(
    metric = rownames(pca$rotation),
    component_1 = pca$rotation[, 1L],
    component_2 = pca$rotation[, 2L],
    stringsAsFactors = FALSE
  )
  score_span <- max(abs(c(score_data$component_1, score_data$component_2)))
  loading_span <- max(abs(c(loading_data$component_1, loading_data$component_2)))
  arrow_scale <- 0.7 * score_span / loading_span
  loading_data$component_1 <- loading_data$component_1 * arrow_scale
  loading_data$component_2 <- loading_data$component_2 * arrow_scale
  labels <- score_data |>
    dplyr::arrange(dplyr::desc(consultas)) |>
    dplyr::slice_head(n = 10L)

  pca_plot <- ggplot2::ggplot(
    score_data,
    ggplot2::aes(x = component_1, y = component_2, color = view)
  ) +
    ggplot2::geom_hline(yintercept = 0, color = "grey85") +
    ggplot2::geom_vline(xintercept = 0, color = "grey85") +
    ggplot2::geom_point(alpha = 0.7, size = 2) +
    ggplot2::geom_text(
      data = labels,
      ggplot2::aes(label = client_ip),
      check_overlap = TRUE,
      vjust = -0.6,
      show.legend = FALSE
    ) +
    ggplot2::geom_segment(
      data = loading_data,
      ggplot2::aes(
        x = 0,
        y = 0,
        xend = component_1,
        yend = component_2
      ),
      inherit.aes = FALSE,
      color = "#c0392b",
      arrow = grid::arrow(length = grid::unit(0.18, "cm"))
    ) +
    ggplot2::geom_text(
      data = loading_data,
      ggplot2::aes(
        x = component_1,
        y = component_2,
        label = metric
      ),
      inherit.aes = FALSE,
      color = "#a93226",
      vjust = -0.5,
      check_overlap = TRUE
    ) +
    ggplot2::labs(
      title = "PCA: perfil de consultas por IP",
      subtitle = paste(
        nrow(sample_data),
        "registros; contagens por IP e proporções dos QTYPEs mais frequentes"
      ),
      x = sprintf("Componente 1 (%.1f%%)", explained[1L]),
      y = sprintf("Componente 2 (%.1f%%)", explained[2L]),
      color = "View predominante"
    ) +
    ggplot2::theme_minimal()
  ggplot2::ggsave(
    file.path(output_dir, "dns_pca_ips.png"),
    plot = pca_plot,
    width = 12,
    height = 8,
    dpi = 150
  )
  invisible(NULL)
}

read_dns <- function(max_rows = NULL) {
  path <- file.path(script_dir, "dns.csv.gz")
  message(
    "Lendo ", basename(path), " (até ",
    format(chunk_size, big.mark = ".", decimal.mark = ","),
    " linhas por bloco; ", workers, " processo(s)",
    if (is.null(max_rows)) ")." else paste0("; limite total de ", max_rows, " linhas)...")
  )
  state <- new_summary()
  cluster <- NULL
  if (workers > 1L) {
    cluster <- parallel::makeCluster(workers)
    on.exit(parallel::stopCluster(cluster), add = TRUE)
    parallel::clusterExport(
      cluster,
      c(
        "new_summary", "add_count",
        "process_chunk", "process_partition"
      ),
      envir = .GlobalEnv
    )
    data_table_threads <- max(1L, available_cores %/% workers)
    if (requireNamespace("data.table", quietly = TRUE)) {
      data.table::setDTthreads(data_table_threads)
    }
    parallel::clusterCall(cluster, function(thread_count) {
      if (requireNamespace("data.table", quietly = TRUE)) {
        data.table::setDTthreads(thread_count)
      }
      NULL
    }, data_table_threads)
  } else if (requireNamespace("data.table", quietly = TRUE)) {
    data.table::setDTthreads(available_cores)
  }
  process_data <- function(data) {
    state$rows_read <- state$rows_read + nrow(data)
    state$chunks_read <- state$chunks_read + 1L
    sample_remaining <- multivariate_sample_limit -
      nrow(state$multivariate_sample)
    if (sample_remaining > 0L) {
      sample_fields <- intersect(
        c("dns_host", "view", "query_type", "flags", "client_ip", "domain"),
        names(data)
      )
      sample_rows <- utils::head(data, sample_remaining)[
        , sample_fields, drop = FALSE
      ]
      state$multivariate_sample <- rbind(
        state$multivariate_sample,
        sample_rows
      )
    }
    if (is.null(cluster)) {
      process_chunk(data, state)
    } else {
      process_parallel_chunk(data, state, cluster)
    }
    if (state$chunks_read %% 5L == 0L) {
      metric_keys <- list(
        time_view = c("hour", "view"),
        query_type_view = c("query_type", "view"),
        host_view = c("dns_host", "view"),
        client_view = c("client_ip", "view"),
        domain_view = c("domain", "view"),
        flags = "flags",
        client_hour = c("hour", "client_ip", "view")
      )
      for (metric in names(metric_keys)) {
        compact_metric(state, metric, metric_keys[[metric]])
      }
      invisible(gc())
    }
    if (state$chunks_read %% 100L == 0L) {
      message(
        "Progresso DNS: ",
        format(state$rows_read, big.mark = ".", scientific = FALSE),
        " linhas lidas."
      )
    }
  }
  connection <- gzfile(path, open = "rt", encoding = "UTF-8")
  on.exit(close(connection), add = TRUE)
  header <- readLines(connection, n = 1L, warn = FALSE)
  if (length(header) != 1L) stop("O arquivo DNS CSV está vazio: ", path)

  position <- 0L
  repeat {
    remaining_rows <- if (is.null(max_rows)) {
      chunk_size
    } else {
      min(chunk_size, max_rows - state$rows_read)
    }
    if (remaining_rows <= 0L) break
    lines <- readLines(connection, n = remaining_rows, warn = FALSE)
    if (length(lines) == 0L) break
    text_connection <- textConnection(paste(c(header, lines), collapse = "\n"))
    data <- tryCatch(
      utils::read.csv(
        text_connection,
        colClasses = "character",
        check.names = FALSE,
        stringsAsFactors = FALSE,
        na.strings = c("", "NA"),
        comment.char = ""
      ),
      finally = close(text_connection)
    )
    if (nrow(data) != length(lines)) {
      stop(
        "O bloco DNS CSV tem linhas quebradas ou registros com newline ",
        "entre aspas; bloco iniciado na linha ", position + 2L, "."
      )
    }
    process_data(data)
    position <- position + nrow(data)
  }
  message(
    "Leitura concluída: ",
    format(
      state$rows_read,
      big.mark = ".",
      decimal.mark = ",",
      scientific = FALSE
    ),
    " linhas em ",
    format(state$chunks_read, big.mark = ".", decimal.mark = ","),
    " bloco(s)."
  )
  state
}

if ("dns" %in% files_to_process) {
  dns <- read_dns(max_rows)
  dns_query_type_view_all <- combine_metric(
    dns, "query_type_view", c("query_type", "view")
  )
  invalid_query_types <- dns_query_type_view_all |>
    dplyr::filter(query_type %in% c("internal", "external"))
  if (nrow(invalid_query_types) > 0L) {
    readr::write_csv(
      invalid_query_types,
      file.path(output_dir, "dns_query_type_inconsistencias.csv")
    )
    message(
      "Aviso: ",
      sum(invalid_query_types$n),
      " registros tinham query_type igual a 'internal'/'external'; ",
      "foram excluidos dos graficos de tipos e listados em ",
      "dns_query_type_inconsistencias.csv."
    )
  }
  dns_query_type_view <- dns_query_type_view_all |>
    dplyr::filter(!query_type %in% c("internal", "external"))
  dns_query_types <- dns_query_type_view |>
    dplyr::group_by(query_type) |>
    dplyr::summarise(n = sum(n), .groups = "drop")
  dns_host_view <- combine_metric(dns, "host_view", c("dns_host", "view"))
  dns_client_view <- combine_metric(dns, "client_view", c("client_ip", "view"))
  dns_domain_view <- combine_metric(dns, "domain_view", c("domain", "view"))
  dns_flags <- combine_metric(dns, "flags", "flags")
  dns_flag_descriptions <- c(
    "+" = "Bit RD (Recursion Desired) presente: o cliente solicita recursao.",
    "-" = "Bit RD ausente: o cliente nao solicita recursao.",
    A = paste(
      "Nao e uma flag de consulta BIND documentada; A e um tipo DNS.",
      "Verifique o alinhamento/parsing deste registro."
    ),
    PTR = paste(
      "Nao e uma flag de consulta BIND documentada; PTR e um tipo DNS.",
      "Verifique o alinhamento/parsing deste registro."
    )
  )
  flag_token_descriptions <- c(
    S = "Consulta assinada (por exemplo, com TSIG).",
    T = "Consulta transportada por TCP.",
    D = "Bit DO (DNSSEC OK): cliente aceita registros DNSSEC.",
    C = "Bit CD (Checking Disabled): cliente pede para desativar validacao.",
    V = "COOKIE de servidor DNS valido recebido.",
    K = "Opcao DNS COOKIE presente, mas sem COOKIE de servidor valido."
  )
  describe_dns_flags <- function(value) {
    if (value %in% names(dns_flag_descriptions)) {
      return(unname(dns_flag_descriptions[[value]]))
    }
    tokens <- regmatches(
      value,
      gregexpr("E\\([0-9]+\\)|[STDCVK]", value, perl = TRUE)
    )[[1L]]
    descriptions <- character()
    if (startsWith(value, "+")) {
      descriptions <- c(descriptions, dns_flag_descriptions[["+"]])
    } else if (startsWith(value, "-")) {
      descriptions <- c(descriptions, dns_flag_descriptions[["-"]])
    }
    for (token in tokens) {
      if (grepl("^E\\(", token)) {
        version <- sub("^E\\(([0-9]+)\\)$", "\\1", token)
        descriptions <- c(
          descriptions,
          paste0("EDNS em uso, versao ", version, ".")
        )
      } else if (token %in% names(flag_token_descriptions)) {
        descriptions <- c(
          descriptions,
          unname(flag_token_descriptions[[token]])
        )
      }
    }
    if (length(descriptions) == 0L) {
      return("Valor nao reconhecido como flag de consulta BIND.")
    }
    paste(unique(descriptions), collapse = " ")
  }

  dns_type_descriptions <- c(
    A = "Endereco IPv4 de um host.",
    A6 = "Endereco IPv6 no formato A6 (obsoleto; substituido por AAAA).",
    AAAA = "Endereco IPv6 de um host.",
    AFSDB = "Localizacao de banco de dados AFS.",
    AMTRELAY = "Relay para Automatic Multicast Tunneling.",
    ANY = "Solicita alguns ou todos os registros disponiveis (QTYPE *).",
    APL = "Lista de prefixos de enderecos.",
    ATMA = "Endereco ATM.",
    AVC = "Application Visibility and Control.",
    BRID = "Identificacao remota de transmissao de aeronave nao tripulada (UAS).",
    CAA = "Autoridade certificadora autorizada para o dominio.",
    CDNSKEY = "DNSKEY(s) que a zona filha solicita publicar no DS.",
    CDS = "Registro DS publicado pela zona filha para sincronizacao.",
    CERT = "Registro de certificado/associacao de chave.",
    CNAME = "Nome canonico: alias para outro nome.",
    CSYNC = "Sincronizacao de dados da zona filha para a zona pai.",
    DHCID = "Identificador de cliente DHCP.",
    DLV = "DNSSEC Lookaside Validation (obsoleto).",
    DNAME = "Redireciona uma subarvore de nomes DNS.",
    DNSKEY = "Chave publica DNSSEC da zona.",
    DOA = "Digital Object Architecture.",
    DS = "Delegation Signer: liga a delegacao a chave DNSSEC da zona filha.",
    DSYNC = "Descoberta de endpoint para sincronizacao de delegacao.",
    EID = "Endpoint Identifier (tipo legado/experimental).",
    EUI48 = "Identificador de equipamento EUI-48.",
    EUI64 = "Identificador de equipamento EUI-64.",
    GID = "Identificador de grupo (tipo reservado).",
    GPOS = "Posicao geografica (tipo legado).",
    HHIT = "Hierarchical Host Identity Tag.",
    HINFO = "Informacoes sobre o host.",
    HIP = "Host Identity Protocol.",
    HTTPS = "Binding de servico compativel com HTTP/HTTPS.",
    IPSECKEY = "Chave para uso com IPsec.",
    ISDN = "Endereco ISDN.",
    IXFR = "Transferencia incremental de zona.",
    KEY = "Registro de chave (tipo legado).",
    KX = "Key Exchanger: servidor de troca de chaves.",
    L32 = "Localizador ILNP de 32 bits.",
    L64 = "Localizador ILNP de 64 bits.",
    LOC = "Informacao de localizacao geografica.",
    LP = "Ponteiro de localizador ILNP.",
    MB = "Nome de dominio de uma caixa postal (experimental/obsoleto).",
    MD = "Destino de correio (obsoleto; use MX).",
    MF = "Encaminhador de correio (obsoleto; use MX).",
    MG = "Membro de grupo de correio (experimental).",
    MINFO = "Informacao de caixa postal ou lista de correio.",
    MR = "Nome de dominio renomeado de correio (experimental).",
    MX = "Servidor de troca de correio (Mail Exchange).",
    NAPTR = "Ponteiro de autoridade de nomes.",
    NID = "Identificador de no ILNP.",
    NIMLOC = "Localizador Nimrod (experimental).",
    NINFO = "Informacao de nome (tipo experimental).",
    NS = "Servidor DNS autoritativo para a zona.",
    NSAP = "Endereco NSAP (formato de endereco de rede OSI).",
    `NSAP-PTR` = "Ponteiro de nome de dominio no formato NSAP (obsoleto).",
    NSEC = "Prova DNSSEC do proximo nome existente na zona.",
    NSEC3 = "Negacao autenticada de existencia DNSSEC com hash.",
    NSEC3PARAM = "Parametros usados para gerar registros NSEC3.",
    NULL = "Registro de dados opacos (experimental).",
    NXT = "Proximo dominio (obsoleto; predecessor de NSEC).",
    OPENPGPKEY = "Chave publica OpenPGP associada ao dominio.",
    PTR = "Ponteiro para outro nome (comum em DNS reverso).",
    PX = "Mapeamento de endereco X.400.",
    RESINFO = "Informacoes do resolver em pares chave/valor.",
    RKEY = "Registro de chave de recurso DNS (tipo experimental).",
    RP = "Responsible Person: contato responsavel pelo dominio.",
    RRSIG = "Assinatura DNSSEC de um conjunto de registros.",
    RT = "Rota para um host intermediario (Route Through).",
    SIG = "Assinatura de seguranca (tipo legado, substituido por RRSIG).",
    SINK = "Registro experimental para dados extensos/experimentais.",
    SMIMEA = "Associacao de certificado/chave S/MIME.",
    SOA = "Inicio da autoridade da zona; inclui serial e temporizadores.",
    SPF = "Sender Policy Framework (hoje normalmente publicado como TXT).",
    SRV = "Localizador de servico (host e porta).",
    SSHFP = "Fingerprint de chave publica SSH.",
    SVCB = "Binding generico de servico.",
    TA = "DNSSEC Trust Authorities (tipo legado/experimental).",
    TALINK = "Ligacao entre trust anchors.",
    TLSA = "Associacao de certificado para TLS (DANE).",
    TXT = "Texto associado ao nome; pode conter dados de varios protocolos.",
    TYPE263 = "CLA: BP Convergence Layer Adapter (registro IANA recente).",
    TYPE264 = "IPN: numero de no de protocolo interplanetario.",
    `TYPE54` = "DELEGPARAM: parametro extensivel de delegacao (registro temporario).",
    `TYPE61440` = "DELEG: delegacao extensivel (registro temporario).",
    TYPE69 = "Valor codificado segundo recomendacao UNECE.",
    TYPE70 = "Valor codificado segundo norma ISO.",
    UID = "Identificador de usuario (tipo reservado).",
    UINFO = "Informacao de usuario (tipo reservado).",
    UNSPEC = "Dados de formato nao especificado (tipo reservado).",
    URI = "Uniform Resource Identifier associado ao nome.",
    WALLET = "Endereco publico de carteira digital.",
    WKS = "Descricao de servicos conhecidos de um host (tipo legado).",
    X25 = "Endereco de rede X.25.",
    ZONEMD = "Digest criptografico dos dados da zona."
  )
  type_legend <- data.frame(
    query_type = names(dns_type_descriptions),
    consultas = 0L,
    significado = unname(dns_type_descriptions),
    stringsAsFactors = FALSE
  )
  known_type_rows <- match(dns_query_types$query_type, type_legend$query_type)
  known_types <- !is.na(known_type_rows)
  type_legend$consultas[known_type_rows[known_types]] <-
    dns_query_types$n[known_types]
  unknown_types <- dns_query_types[!known_types, , drop = FALSE]
  if (nrow(unknown_types) > 0L) {
    type_legend <- dplyr::bind_rows(
      type_legend,
      data.frame(
        query_type = unknown_types$query_type,
        consultas = unknown_types$n,
        significado = paste(
          "Tipo sem descricao mapeada; consulte o registro IANA.",
          "Pode ser um tipo numerico TYPE<n>."
        ),
        stringsAsFactors = FALSE
      )
    )
  }
  readr::write_csv(
    type_legend,
    file.path(output_dir, "dns_legenda_query_types.csv")
  )
  flag_legend <- data.frame(
    flags = dns_flags$flags,
    consultas = dns_flags$n,
    significado = vapply(
      dns_flags$flags, describe_dns_flags, character(1)
    ),
    stringsAsFactors = FALSE
  )
  readr::write_csv(
    flag_legend,
    file.path(output_dir, "dns_legenda_flags.csv")
  )

  save_time_plot(
    combine_metric(dns, "time_view", c("hour", "view")),
    "view", "Consultas DNS por hora e tipo de view", "dns_tempo_view.png"
  )
  save_bar(
    dns_query_types,
    "query_type", "Tipos de consulta DNS mais frequentes", "dns_tipos_consulta.png"
  )
  save_grouped_bar(
    dns_query_type_view,
    "query_type", "view",
    "Tipos DNS mais consultados por rede interna/externa",
    "dns_tipos_consulta_view.png", top = 15L, position = "dodge"
  )
  save_bar(
    dns_domain_view |>
      dplyr::group_by(domain) |>
      dplyr::summarise(n = sum(n), .groups = "drop"),
    "domain", "Domínios mais consultados", "dns_top_dominios.png"
  )
  save_grouped_bar(
    dns_domain_view,
    "domain", "view", "10 domínios mais consultados por rede interna/externa",
    "dns_top_dominios_view.png", top = 10L, position = "dodge"
  )
  save_bar(
    dns_client_view |>
      dplyr::group_by(client_ip) |>
      dplyr::summarise(n = sum(n), .groups = "drop"),
    "client_ip", "Clientes com mais consultas DNS", "dns_top_clientes.png"
  )
  save_grouped_bar(
    dns_client_view,
    "client_ip", "view", "10 IPs com mais consultas por rede interna/externa",
    "dns_top_clientes_view.png", top = 10L, position = "dodge"
  )
  save_bar(
    dns_host_view |>
      dplyr::group_by(dns_host) |>
      dplyr::summarise(n = sum(n), .groups = "drop"),
    "dns_host", "Consultas por servidor DNS", "dns_servidores.png"
  )
  save_grouped_bar(
    dns_host_view,
    "dns_host", "view", "Comparacao de consultas no ns1 e ns2 por view",
    "dns_servidores_view.png", top = 10L, position = "dodge"
  )
  dns_hourly_clients <- combine_metric(
    dns, "client_hour", c("hour", "client_ip", "view")
  )
  if (nrow(dns_hourly_clients) > 0L) {
    dns_hourly_clients <- dns_hourly_clients |>
      dplyr::group_by(client_ip, view) |>
      dplyr::summarise(n = max(n), .groups = "drop")
  }
  save_grouped_bar(
    dns_hourly_clients,
    "client_ip", "view",
    "IPs com maior pico de consultas DNS em uma hora (heuristica, nao prova ataque)",
    "dns_picos_consultas_clientes.png", top = 10L, position = "dodge"
  )
  if (nrow(dns$multivariate_sample) > 0L) {
    message(
      "Gerando MCA/PCA com ",
      nrow(dns$multivariate_sample),
      " registros iniciais da amostra multivariada."
    )
    save_mca_plots(dns$multivariate_sample)
    save_pca_plot(dns$multivariate_sample)
  } else {
    message("MCA/PCA não geradas: não há registros DNS na amostra.")
  }
}

message("Concluído. Gráficos salvos em: ", output_dir)
