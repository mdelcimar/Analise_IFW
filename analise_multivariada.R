#!/usr/bin/env Rscript

required_packages <- c("readr", "dplyr", "ggplot2", "FactoMineR", "factoextra", "corrplot")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0L) {
  stop(
    "Instale os pacotes necessários antes de executar: ",
    paste(missing_packages, collapse = ", ")
  )
}

input_types <- c("dns", "https", "ldap", "router", "sql")
categorical_fields <- list(
  dns = c("dns_host", "view", "query_type", "flags"),
  https = c("log_type", "module", "severity", "error_code"),
  ldap = c("event_type", "operation", "scope", "deref", "tag", "error_code"),
  router = c("channel", "action", "protocol", "service", "input_zone", "output_zone"),
  sql = c("event_type", "command", "query_type", "user", "database")
)
numeric_fields <- list(
  dns = character(),
  https = character(),
  ldap = c("query_time", "elapsed_time", "entries"),
  router = c(
    "bytes_up", "bytes_down", "total_bytes", "packets_in",
    "packets_out", "bytes_in", "bytes_out"
  ),
  sql = character()
)
preferred_group <- c(
  dns = "view",
  https = "severity",
  ldap = "operation",
  router = "channel",
  sql = "event_type"
)

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
script_dir <- if (length(script_arg) > 0L) {
  path <- sub("^--file=", "", script_arg[[1L]])
  path <- gsub("~+~", " ", path, fixed = TRUE)
  dirname(normalizePath(path, winslash = "/", mustWork = TRUE))
} else {
  getwd()
}
output_dir <- file.path(script_dir, "graficos_multivariados")

parse_arguments <- function(args) {
  selected_file <- NULL
  max_sample <- 5000L
  seen_file <- FALSE
  seen_sample <- FALSE
  i <- 1L

  while (i <= length(args)) {
    arg <- args[[i]]
    if (arg %in% c("--help", "-h")) {
      cat(
        "Uso: Rscript analise_multivariada.R ",
        "[--arquivo dns|https|ldap|router|sql] [--max-amostra N]\n",
        "Sem --arquivo, processa os cinco arquivos .csv.gz.\n",
        "Amostra padrão: até 5000 registros válidos do início de cada arquivo ",
        "(ordem cronológica).\n",
        sep = ""
      )
      quit(status = 0L)
    }

    if (arg == "--arquivo") {
      if (seen_file || i == length(args)) {
        stop("Use --arquivo uma vez, seguido do nome de um arquivo.")
      }
      seen_file <- TRUE
      i <- i + 1L
      selected_file <- tolower(basename(args[[i]]))
      selected_file <- sub("\\.csv\\.gz$", "", selected_file)
      if (!selected_file %in% input_types) {
        stop("Arquivo inválido. Escolha: ", paste(input_types, collapse = ", "))
      }
    } else if (arg == "--max-amostra") {
      if (seen_sample || i == length(args)) {
        stop("--max-amostra deve ser informado uma vez, seguido de um inteiro positivo.")
      }
      seen_sample <- TRUE
      i <- i + 1L
      max_sample <- suppressWarnings(as.integer(args[[i]]))
      if (is.na(max_sample) || max_sample < 2L) {
        stop("--max-amostra deve ser um inteiro maior ou igual a 2.")
      }
    } else {
      stop("Argumento desconhecido: ", arg, ". Use --help para ver as opções.")
    }
    i <- i + 1L
  }

  list(file = selected_file, max_sample = max_sample)
}

options <- parse_arguments(commandArgs(trailingOnly = TRUE))
files_to_process <- if (is.null(options$file)) input_types else options$file
missing_files <- files_to_process[
  !file.exists(file.path(script_dir, paste0(files_to_process, ".csv.gz")))
]
if (length(missing_files) > 0L) {
  stop(
    "Não encontrei estes arquivos na pasta do script: ",
    paste0(missing_files, ".csv.gz", collapse = ", ")
  )
}

sample_log <- function(type, max_sample) {
  path <- file.path(script_dir, paste0(type, ".csv.gz"))
  message("Lendo até ", max_sample, " registros válidos de ", basename(path), "...")
  raw_limit <- as.integer(min(as.double(max_sample) * 2, .Machine$integer.max))
  data <- readr::read_csv(
    path,
    n_max = raw_limit,
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE,
    show_col_types = FALSE
  )
  if ("parse_error" %in% names(data)) {
    data <- data[is.na(data$parse_error) | !nzchar(trimws(data$parse_error)), , drop = FALSE]
  }
  data <- utils::head(data, max_sample)
  message(
    "Registros válidos na amostra: ",
    format(nrow(data), big.mark = ".", decimal.mark = ","),
    " (limite de leitura bruta: ",
    format(raw_limit, big.mark = ".", decimal.mark = ","), ")."
  )
  data
}

prepare_categories <- function(data, type) {
  fields <- intersect(categorical_fields[[type]], names(data))
  if (length(fields) == 0L) return(data.frame())

  prepared <- lapply(fields, function(field) {
    values <- trimws(as.character(data[[field]]))
    values[is.na(values) | !nzchar(values)] <- "(ausente)"
    factor(values)
  })
  names(prepared) <- fields
  prepared <- as.data.frame(prepared, check.names = FALSE)
  keep <- vapply(prepared, function(x) {
    nlevels(droplevels(x)) >= 2L && nlevels(droplevels(x)) <= 100L
  }, logical(1))

  skipped <- names(prepared)[!keep]
  if (length(skipped) > 0L) {
    message(
      "Variáveis categóricas constantes ou com mais de 100 níveis excluídas: ",
      paste(skipped, collapse = ", ")
    )
  }
  droplevels(prepared[keep])
}

prepare_numeric <- function(data, type) {
  fields <- intersect(numeric_fields[[type]], names(data))
  if (length(fields) == 0L) return(data.frame())

  prepared <- lapply(fields, function(field) {
    values <- suppressWarnings(as.numeric(data[[field]]))
    values[!is.finite(values)] <- NA_real_
    observed <- values[!is.na(values)]
    if (length(observed) == 0L) return(NULL)
    values[is.na(values)] <- stats::median(observed)
    if (all(values >= 0)) values <- log1p(values)
    values
  })
  names(prepared) <- fields
  prepared <- as.data.frame(prepared, check.names = FALSE)
  keep <- vapply(prepared, function(x) {
    is.numeric(x) && is.finite(stats::sd(x)) && stats::sd(x) > 0
  }, logical(1))

  skipped <- names(prepared)[!keep]
  if (length(skipped) > 0L) {
    message("Variáveis numéricas sem variação excluídas: ", paste(skipped, collapse = ", "))
  }
  prepared[keep]
}

save_ggplot <- function(plot, path, width = 10, height = 7) {
  ggplot2::ggsave(path, plot = plot, width = width, height = height, dpi = 150)
}

save_coordinate_plot <- function(coordinates, path, title) {
  png(path, width = 1500, height = 1100, res = 150)
  on.exit(dev.off(), add = TRUE)
  corrplot::corrplot(
    as.matrix(coordinates),
    is.corr = FALSE,
    col = grDevices::colorRampPalette(c("darkred", "white", "darkblue"))(20),
    mar = c(0, 0, 2, 0),
    cl.offset = 0.2,
    title = title
  )
}

save_mca_plots <- function(type, categories, folder, group) {
  if (ncol(categories) < 2L || nrow(categories) < 3L) {
    message(type, ": MCA não gerada (são necessárias 2 variáveis categóricas e 3 linhas).")
    return(invisible(NULL))
  }

  result <- FactoMineR::MCA(categories, graph = FALSE)
  save_ggplot(
    factoextra::fviz_eig(result, addlabels = TRUE),
    file.path(folder, paste0(type, "_mca_variancia.png"))
  )
  save_coordinate_plot(
    result$var$coord,
    file.path(folder, paste0(type, "_mca_coordenadas.png")),
    "Coordenadas das categorias nos eixos da MCA"
  )
  save_ggplot(
    factoextra::fviz_mca_var(result, repel = TRUE),
    file.path(folder, paste0(type, "_mca_categorias.png"))
  )

  if (group %in% names(categories) && nlevels(categories[[group]]) > 1L) {
    individual_plot <- factoextra::fviz_mca_ind(
      result,
      geom = "point",
      habillage = categories[[group]],
      addEllipses = FALSE,
      title = paste("MCA - indivíduos por", group)
    )
  } else {
    individual_plot <- factoextra::fviz_mca_ind(
      result,
      geom = "point",
      title = "MCA - indivíduos"
    )
  }
  save_ggplot(individual_plot, file.path(folder, paste0(type, "_mca_individuos.png")))
  invisible(result)
}

save_pca_plots <- function(type, numeric_data, group_values, folder) {
  if (ncol(numeric_data) < 2L || nrow(numeric_data) < 3L) {
    message(type, ": PCA não gerada (são necessárias 2 métricas numéricas variáveis).")
    return(invisible(NULL))
  }

  component_count <- min(5L, ncol(numeric_data), nrow(numeric_data) - 1L)
  result <- FactoMineR::PCA(
    numeric_data,
    scale.unit = TRUE,
    ncp = component_count,
    graph = FALSE
  )
  save_ggplot(
    factoextra::fviz_eig(result, addlabels = TRUE),
    file.path(folder, paste0(type, "_pca_variancia.png"))
  )
  save_coordinate_plot(
    result$var$coord,
    file.path(folder, paste0(type, "_pca_coordenadas.png")),
    "Coordenadas das métricas nos componentes"
  )
  save_ggplot(
    factoextra::fviz_pca_var(result, repel = TRUE),
    file.path(folder, paste0(type, "_pca_variaveis.png"))
  )

  if (!is.null(group_values) && nlevels(group_values) > 1L) {
    ind_plot <- factoextra::fviz_pca_ind(
      result,
      habillage = group_values,
      geom.ind = "point",
      addEllipses = FALSE,
      title = "PCA - indivíduos"
    )
    biplot <- factoextra::fviz_pca_biplot(
      result,
      habillage = group_values,
      geom.ind = "point",
      label = "var",
      repel = TRUE,
      title = "PCA - biplot"
    )
  } else {
    ind_plot <- factoextra::fviz_pca_ind(result, geom.ind = "point")
    biplot <- factoextra::fviz_pca_biplot(result, geom.ind = "point", label = "var", repel = TRUE)
  }
  save_ggplot(ind_plot, file.path(folder, paste0(type, "_pca_individuos.png")))
  save_ggplot(biplot, file.path(folder, paste0(type, "_pca_biplot.png")))
  invisible(result)
}

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
for (type in files_to_process) {
  sample_data <- sample_log(type, options$max_sample)
  if (is.null(sample_data) || nrow(sample_data) < 3L) {
    message(type, ": amostra insuficiente para análise.")
    next
  }

  folder <- file.path(output_dir, type)
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  categories <- prepare_categories(sample_data, type)
  numeric_data <- prepare_numeric(sample_data, type)
  group <- preferred_group[[type]]
  group_values <- if (group %in% names(categories)) categories[[group]] else NULL

  save_mca_plots(type, categories, folder, group)
  save_pca_plots(type, numeric_data, group_values, folder)
}

message("Concluído. Gráficos salvos em: ", output_dir)
